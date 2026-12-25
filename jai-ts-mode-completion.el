;;; jai-ts-mode-completion.el --- Native completion for Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-doc)
(require 'jai-ts-mode-context)

(defconst jai-ts-mode-completion--module-script
  "for f in * .[!.]* ..?*; do
  if [ -d \"$f\" ]; then
    [ -f \"$f/module.jai\" ] || f=\"$f/\"
  elif [ -f \"$f\" ]; then
    case \"$f\" in
      .jai) ;;
      *.jai) f=${f%.jai} ;;
      *) continue ;;
    esac
  else
    continue
  fi
  printf '%s\\0' \"$f\"
done"
  "List module names with NUL separators, without interpolating paths.")

(defun jai-ts-mode-completion--remote-modules (dir)
  "Classify modules in DIR in one remote call, or return nil for fallback."
  (let ((default-directory (file-name-as-directory dir))
        (process-file-side-effects nil))
    (condition-case nil
        (with-temp-buffer
          (when (and (eq 0 (process-file "sh" nil t nil "-c" jai-ts-mode-completion--module-script))
                     (eq (char-before (point-max)) 0))
            (split-string (buffer-string) "\0" t)))
      (file-error nil))))

(defun jai-ts-mode-completion--module-names (dir)
  "Find single-file and directory-style modules in DIR."
  (when (and (jai-ts-mode-index-same-host-p dir (jai-ts-mode-index-directory))
             (file-accessible-directory-p dir))
    (or (and (file-remote-p dir) (jai-ts-mode-completion--remote-modules dir))
        (cl-loop for path in (directory-files dir t directory-files-no-dot-files-regexp t)
                 when (and (string-suffix-p ".jai" path) (file-regular-p path))
                 collect (file-name-base path)
                 else when (and (file-directory-p path)
                                (file-regular-p (expand-file-name "module.jai" path)))
                 collect (file-name-nondirectory path)
                 else when (file-directory-p path)
                 collect (concat (file-name-nondirectory path) "/")))))

(defun jai-ts-mode-completion--path (quote end)
  "Complete literal import and load paths, including incomplete strings."
  (let ((dir (jai-ts-mode-index-directory)))
    (when (eq (char-after quote) ?\")
      (goto-char quote)
      (skip-chars-backward " \t")
      (let ((finish (point)))
        (skip-chars-backward "a-zA-Z_, \t")
        (when (and (eq (char-before) ?#)
                   (not (nth 8 (save-excursion (syntax-ppss (1- (point)))))))
          (let* ((directive (replace-regexp-in-string
                             "[ \t]" "" (buffer-substring-no-properties (point) finish)))
                 (prefix (buffer-substring-no-properties (1+ quote) end))
                 (subdir (or (file-name-directory prefix) ""))
                 (path (jai-ts-mode-index-host-path subdir dir))
                 (base (and path (expand-file-name path dir)))
                 (module (equal directive "import"))
                 (directory (equal directive "import,dir"))
                 (items
                  (cond
                   ((not base) nil)
                   (module
                    (delete-dups
                     (cl-mapcan (lambda (root)
                                  (jai-ts-mode-completion--module-names
                                   (expand-file-name path root)))
                                (jai-ts-mode-index-module-dirs dir))))
                   ((and (or directory (member directive '("load" "import,file")))
                         (jai-ts-mode-index-same-host-p base dir) (file-accessible-directory-p base))
                    (cl-loop for name in (file-name-all-completions "" base)
                             unless (member name '("./" "../"))
                             when (or (string-suffix-p "/" name)
                                      (and (not directory) (string-suffix-p ".jai" name)))
                             collect name)))))
            (when items
              (list (+ 1 quote (length subdir))
                    (save-excursion (goto-char end) (skip-chars-forward "^/\"\n")
                                    (when (eq (char-after) ?/)
                                      (setq items (seq-filter (lambda (s) (string-suffix-p "/" s)) items))
                                      (forward-char))
                                    (point)) items :exclusive 'no
                    :annotation-function (lambda (_) (if module "  module" "  path"))))))))))

(defun jai-ts-mode-completion--annotation (entry)
  (let ((kind (jai-ts-mode-entry-kind entry))
        (file (jai-ts-mode-entry-file entry)))
    (concat "  " (pcase kind
                   ("procedure_declaration" "proc")
                   ("variable_declaration" "var")
                   ("const_declaration" "const")
                   (_ (string-remove-suffix "_declaration" kind)))
            (when (and file (not (equal file buffer-file-name)))
              (concat "  " (if (equal (file-name-nondirectory file) "module.jai")
                               (file-name-nondirectory (directory-file-name (file-name-directory file)))
                             (file-name-nondirectory file)))))))

(defun jai-ts-mode-completion--symbols (start end)
  (let* ((node (treesit-node-at (if (< start end) start (max (point-min) (1- end))) 'jai))
         (locals (jai-ts-mode-visible-locals node start))
         (member (jai-ts-mode-context-completion node start locals))
         (table (or member
                  (jai-ts-mode-using-view (jai-ts-mode-index-view) node start)))
         (candidates (when table
                       (jai-ts-mode-index-completion-table table (unless member locals)))))
    (when candidates
      (list start end candidates :exclusive 'no
            :company-doc-buffer
            (jai-ts-mode-doc-provider table (unless member locals) start)
            :annotation-function
            (lambda (s)
              (if (and (not member) (assoc s locals)) "  local"
                (when-let* ((entry (car (jai-ts-mode-index-get s table))))
                  (jai-ts-mode-completion--annotation entry))))))))

(defun jai-ts-mode-completion--pad (name fixed)
  "Insert the gaps of FIXED in NAME, retaining the declaration's case."
  (let ((pos 0))
    (while (string-match jai-ts-mode--identifier-gap fixed pos)
      (let ((i (match-beginning 0)))
        (setq name (concat (substring name 0 i) (match-string 0 fixed) (substring name i))
              pos (match-end 0))))
    name))

(defun jai-ts-mode-completion--aligned (node pos)
  "Complete an aligned identifier at POS, retaining its typed padding."
  (let* ((start (treesit-node-start node))
         (end (max pos (treesit-node-end node)))
         (raw (buffer-substring-no-properties start end))
         (gap-end (string-match "[^\\\\ \t\n\r\v\f]*\\'" raw))
         (fixed (substring raw 0 gap-end))
         (canonical (lambda (s) (replace-regexp-in-string jai-ts-mode--identifier-gap "" s t t)))
         (prefix (funcall canonical fixed))
         (cap (jai-ts-mode-completion--symbols start end)))
    (when cap
      (let* ((props (nthcdr 3 cap))
             (doc (plist-get props :company-doc-buffer))
             (annotation (plist-get props :annotation-function))
             ;; Only the part up to the last alignment is fixed.  Leave the
             ;; final segment to the frontend's usual completion style.
             (names (let ((completion-regexp-list nil))
                      (all-completions prefix (nth 2 cap)))))
        (when names
          (list start end
                (cl-loop for s in names when (> (length s) (length prefix))
                         collect (jai-ts-mode-completion--pad s fixed))
                :exclusive 'no
                :company-doc-buffer (lambda (s) (funcall doc (funcall canonical s)))
                :annotation-function (lambda (s) (funcall annotation (funcall canonical s)))))))))

(defun jai-ts-mode-completion-at-point ()
  "Complete visible bindings, namespaces and source paths at point."
  (let ((jai-ts-mode-index-typing t))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (let* ((state (syntax-ppss)) (end (point))
                 (node (treesit-node-at (max (point-min) (1- end)) 'jai))
                 (kind (treesit-node-type node))
                 (id (if (eq (char-before) ?.) (treesit-node-at end 'jai) node)))
            (cond
             ((or (nth 4 state) (member kind '("heredoc_body" "line_comment" "comment"))
                  (and (equal kind "block_comment") (< end (treesit-node-end node)))) nil)
             ((equal kind "string") (jai-ts-mode-completion--path (treesit-node-start node) end))
             ((and (nth 3 state) (not (equal kind "identifier"))) (jai-ts-mode-completion--path (nth 8 state) end))
             ((and (equal (treesit-node-type id) "identifier")
                   (<= (treesit-node-start id) end (treesit-node-end id))
                   (save-excursion (goto-char (treesit-node-end id))
                                   (search-backward "\\" (treesit-node-start id) t)))
              (jai-ts-mode-completion--aligned id end))
             ((and (memq (char-before) '(?\\ ?\s ?\t ?\n ?\r ?\v ?\f))
                   (progn (skip-chars-backward " \t\n\r\v\f") (eq (char-before) ?\\)))
              (let ((id (treesit-node-at (max (point-min) (- (point) 2)) 'jai)))
                (when (and (equal (treesit-node-type id) "identifier")
                           (= (treesit-node-end id) (1- (point))))
                  (jai-ts-mode-completion--aligned id end))))
             (t (goto-char end) (skip-syntax-backward "w_")
                (when (or (< (point) end) (eq (char-before) ?.))
                  (jai-ts-mode-completion--symbols
                   (point) (save-excursion (goto-char end) (skip-syntax-forward "w_") (point))))))))))))

(provide 'jai-ts-mode-completion)
;;; jai-ts-mode-completion.el ends here
