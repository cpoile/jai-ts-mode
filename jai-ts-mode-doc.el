;;; jai-ts-mode-doc.el --- Jai signatures and completion documentation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-targets)

(defvar-local jai-ts-mode-doc--snippets nil
  "Fontified declarations without argument highlights or comments.")
(defvar-local jai-ts-mode-doc--settings nil)
(defvar-local jai-ts-mode-doc--characters 0)

(defun jai-ts-mode-doc--render (code procedure settings)
  "Fontify CODE using the source buffer's Jai font-lock SETTINGS.
Complete a PROCEDURE with a temporary body so the parser recognizes its
signature.  Never run mode hooks or start source tools for a snippet."
  (with-temp-buffer
    (insert code)
    (cond (procedure (insert " {}"))
          ;; A multiline struct preview can end inside its parameter list.
          ((memq (char-before) '(?, ?\()) (insert ") {}"))
          ((eq (char-before) ?{) (insert "}"))
          ((not (eq (char-before) ?\;)) (insert ";")))
    (setq-local treesit-primary-parser (treesit-parser-create 'jai)
                treesit-font-lock-settings settings)
    (treesit-font-lock-fontify-region (point-min) (point-max))
    (buffer-substring (point-min) (+ (point-min) (length code)))))

(defun jai-ts-mode-doc--fontify (code &optional procedure)
  "Return highlighted CODE, reusing signatures while typing in a call."
  (if (not treesit-font-lock-settings) code
    ;; Recomputing features mutates settings in place.  Keep a snapshot,
    ;; including the queries, instead of retaining the live settings list.
    (unless (equal jai-ts-mode-doc--settings treesit-font-lock-settings)
      (setq jai-ts-mode-doc--settings (copy-tree treesit-font-lock-settings)
            jai-ts-mode-doc--snippets (make-hash-table :test #'equal)
            jai-ts-mode-doc--characters 0))
    (let ((key (cons procedure code)))
      (or (gethash key jai-ts-mode-doc--snippets)
          (let ((text (jai-ts-mode-doc--render code procedure treesit-font-lock-settings)))
            ;; Allow broad overload sets, while bounding retained source text.
            (when (<= (length code) 4096)
              (when (> (+ jai-ts-mode-doc--characters (length code)) 16384)
                (clrhash jai-ts-mode-doc--snippets)
                (setq jai-ts-mode-doc--characters 0))
              (cl-incf jai-ts-mode-doc--characters (length code))
              (puthash key text jai-ts-mode-doc--snippets))
            text)))))

(defun jai-ts-mode-doc--with-comment (code comment)
  "Separate CODE from a nonempty COMMENT by one blank line."
  (let ((body (and comment (string-trim comment))))
    (if (or (null body) (string-empty-p body)) code
      (concat code "\n\n" body))))

(defun jai-ts-mode-doc-callable-p (entry)
  "Whether hydrated ENTRY has an explicit procedure signature."
  (or (equal (jai-ts-mode-entry-kind entry) "procedure_declaration")
      (and (member (jai-ts-mode-entry-kind entry) '("parameter" "variable_declaration"))
           (or (jai-ts-mode-entry-parameters entry) (jai-ts-mode-entry-result entry)
               ;; A callback with no parameters or result has no other
               ;; signature metadata.  Verify that it isn't a grouped type.
               (and (jai-ts-mode-entry-type entry)
                    (string-match-p (rx bos (or "(" "#type")) (jai-ts-mode-entry-type entry))
                    (jai-ts-mode-index--read-source
                     entry (lambda ()
                             (jai-ts-mode-index--callback
                              (treesit-node-parent (treesit-node-at (jai-ts-mode-entry-pos entry) 'jai))))))))))

(defun jai-ts-mode-doc-signature (entry &optional index named previous)
  "Format ENTRY, highlighting the argument selected by INDEX or NAMED.
PREVIOUS holds argument labels in call order, for positional arguments
following named ones."
  (when (jai-ts-mode-index-hydrate entry)
    (let* ((params (jai-ts-mode-entry-parameters entry))
           (vararg (seq-position params t (lambda (p _) (jai-ts-mode-param-variadic-p p))))
           (active (cond ((null index) nil)
                         (previous
                          (let ((pairs (jai-ts-mode-call--match
                                        params (append previous (list (cons named t))))))
                            (unless (eq pairs :invalid) (caar (last pairs)))))
                         (named (assoc named params))
                         ((and vararg (>= index vararg)) (nth vararg params))
                         (t (nth index params))))
           (result (jai-ts-mode-entry-result entry))
           (procedure (equal (jai-ts-mode-entry-kind entry) "procedure_declaration"))
           (head (concat (jai-ts-mode-entry-name entry) (if procedure " :: (" ": (")))
           (code (concat head (mapconcat #'jai-ts-mode-param-text params ", ") ")"
                         (when result (concat " -> " result))))
           (text (jai-ts-mode-doc--fontify code procedure)))
      (if (not active) text
        ;; The active argument changes independently of the cached syntax.
        (let ((start (+ (length head)
                        (cl-loop for param in params until (eq param active)
                                 sum (+ 2 (length (jai-ts-mode-param-text param))))))
              (copy (copy-sequence text)))
          (add-face-text-property start (+ start (length (jai-ts-mode-param-text active)))
                                  'eldoc-highlight-function-argument nil copy)
          copy)))))

(defun jai-ts-mode-doc--format (entry)
  "Format a hydrated ENTRY for documentation."
  (let* ((file (jai-ts-mode-entry-file entry))
         (code (if (jai-ts-mode-doc-callable-p entry)
                   (jai-ts-mode-doc-signature entry)
                 (jai-ts-mode-doc--fontify
                  (or (jai-ts-mode-entry-display entry)
                      (string-trim (jai-ts-mode-entry-summary entry)))))))
    (concat (jai-ts-mode-doc--with-comment code (jai-ts-mode-entry-doc entry))
            (when file (concat "\n" (propertize (file-name-nondirectory file) 'face 'shadow))))))

(defun jai-ts-mode-doc--text (entries)
  "Format ENTRIES only when every overload is still available."
  (when-let* ((details (jai-ts-mode-index-hydrate-entries entries t)))
    (mapconcat #'jai-ts-mode-doc--format details "\n\n")))

(defun jai-ts-mode-doc-at-point ()
  "Return documentation for the Jai identifier at point, or nil.
Look up the complete identifier even at its first character.  The returned
string is independent of the completion UI and retains signature faces."
  (when (and (bound-and-true-p jai-ts-mode-tools-mode) (jai-ts-mode--parser))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (when-let* ((node (jai-ts-mode--node-at-point))
                      ((equal (treesit-node-type node) "identifier")))
            (let* ((name (jai-ts-mode--identifier node))
                   (binding (jai-ts-mode-targets-binding name node))
                   (id (if (jai-ts-mode-declaration-name-p node) node (cdr binding))))
              (jai-ts-mode-doc--text
               (cond
                ((and id (equal (treesit-node-type (treesit-node-parent id)) "procedure_declaration"))
                 (jai-ts-mode-targets-local-procedures name node id))
                (id (list (jai-ts-mode-index--entry (treesit-node-parent id) id buffer-file-name 'local)))
                (binding nil) ; An implicit iterator shadows outer declarations.
                (t (jai-ts-mode-targets name node)))))))))))

(defun jai-ts-mode-doc--refresh (name start)
  "Resolve NAME again at the edited completion prefix START."
  (save-excursion
    (goto-char start)
    (let* ((jai-ts-mode-index-typing t)
           (node (treesit-node-at (point) 'jai))
           (locals (jai-ts-mode-visible-locals node (point))))
      (if-let* ((table (jai-ts-mode-context-completion node (point) locals)))
          (jai-ts-mode-index-get name table)
        (if (assoc name locals) (jai-ts-mode-types--lookup name nil locals)
          (jai-ts-mode-types-lookup name node))))))

(defun jai-ts-mode-doc-provider (table locals &optional start)
  "Return a lazy documentation callback for TABLE and LOCALS.
After an edit, resolve at prefix START instead of reusing old declarations."
  (let ((source (current-buffer))
        (tick (buffer-chars-modified-tick))
        (prefix (and start (copy-marker start)))
        (positions (mapcar (lambda (b) (cons (car b) (and (cdr b) (treesit-node-start (cdr b)))))
                           locals)))
    (lambda (name)
      (when (and (buffer-live-p source)
                 (buffer-local-value 'jai-ts-mode-tools-mode source)
                 (jai-ts-mode--parser source))
        (with-current-buffer source
          (save-restriction
            (widen)
            (let* ((binding (assoc name positions))
                   (entries
                    (cond
                     ((/= tick (buffer-chars-modified-tick))
                      (and prefix (jai-ts-mode-doc--refresh name prefix)))
                     ((not binding) (jai-ts-mode-index-get name table))
                     ((cdr binding)
                      (let ((id (treesit-node-at (cdr binding) 'jai)))
                        (jai-ts-mode-types--lookup name nil (list (cons name id))))))))
              (when-let* ((text (jai-ts-mode-doc--text entries)))
                (with-current-buffer (get-buffer-create " *jai-completion-doc*")
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert text)
                    (goto-char (point-min)))
                  (current-buffer))))))))))

(provide 'jai-ts-mode-doc)
;;; jai-ts-mode-doc.el ends here
