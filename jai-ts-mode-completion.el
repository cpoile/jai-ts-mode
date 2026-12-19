;;; jai-ts-mode-completion.el --- Native completion for Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-index)

(defcustom jai-ts-mode-enable-completion t
  "Offer completion at point in new Jai buffers."
  :type 'boolean :group 'jai-ts)

(defun jai-ts-mode-completion--module-names (dir)
  "Find single-file and directory-style modules in DIR."
  (when (and (not (file-remote-p dir)) (file-accessible-directory-p dir))
    (cl-loop for path in (directory-files dir t directory-files-no-dot-files-regexp t)
             when (and (string-suffix-p ".jai" path) (file-regular-p path))
             collect (file-name-base path)
             else when (and (file-directory-p path)
                            (file-regular-p (expand-file-name "module.jai" path)))
             collect (file-name-nondirectory path)
             else when (file-directory-p path)
             collect (concat (file-name-nondirectory path) "/"))))

(defun jai-ts-mode-completion--path (quote end)
  "Complete literal import and load paths, including incomplete strings."
  (let ((dir (jai-ts-mode-index-directory)))
    (when (and (not (file-remote-p dir)) (eq (char-after quote) ?\"))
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
                 (base (expand-file-name subdir dir))
                 (module (equal directive "import"))
                 (directory (equal directive "import,dir"))
                 (items
                  (cond
                   (module
                    (delete-dups
                     (cl-mapcan (lambda (root)
                                  (jai-ts-mode-completion--module-names
                                   (expand-file-name subdir root)))
                                (jai-ts-mode-index-module-dirs dir))))
                   ((and (or directory (member directive '("load" "import,file")))
                         (not (file-remote-p base)) (file-accessible-directory-p base))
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
  (let* ((node (treesit-node-at (max (point-min) (1- end)) 'jai))
         (locals (jai-ts-mode-visible-locals node start))
         (member (eq (char-before start) ?.))
         (receiver (and member
                        (progn (goto-char (1- start))
                               (let ((last (point)))
                                 (skip-syntax-backward "w_")
                                 (unless (eq (char-before) ?.)
                                   (buffer-substring-no-properties (point) last))))))
         (table (cond
                 ((not member) (jai-ts-mode-index-visible))
                 ((and receiver (not (string-empty-p receiver)) (not (assoc receiver locals)))
                  (jai-ts-mode-index-visible receiver))))
         (names (when table (hash-table-keys table))))
    (unless member
      (dolist (local locals)
        (unless (gethash (car local) table) (push (car local) names))))
    (when names
      (list start end names :exclusive 'no
            :annotation-function
            (lambda (s)
              (if (and (not member) (assoc s locals)) "  local"
                (when-let* ((entry (car (gethash s table))))
                  (jai-ts-mode-completion--annotation entry))))))))

(defun jai-ts-mode-completion-at-point ()
  "Complete visible bindings, namespaces and source paths at point."
  (let ((jai-ts-mode-index-typing t))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (let* ((state (syntax-ppss)) (end (point))
                 (node (treesit-node-at (max (point-min) (1- end)) 'jai))
                 (kind (treesit-node-type node)))
            (cond
             ((or (nth 4 state) (member kind '("heredoc_body" "line_comment" "comment"))
                  (and (equal kind "block_comment") (< end (treesit-node-end node)))) nil)
             ((equal kind "string") (jai-ts-mode-completion--path (treesit-node-start node) end))
             ((and (nth 3 state) (not (equal kind "identifier"))) (jai-ts-mode-completion--path (nth 8 state) end))
             (t (skip-syntax-backward "w_")
                (when (or (< (point) end) (eq (char-before) ?.))
                  (jai-ts-mode-completion--symbols
                   (point) (save-excursion (goto-char end) (skip-syntax-forward "w_") (point))))))))))))

(provide 'jai-ts-mode-completion)
;;; jai-ts-mode-completion.el ends here
