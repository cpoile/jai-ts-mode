;;; jai-ts-mode-doc.el --- Jai signatures and completion documentation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-targets)

(defun jai-ts-mode-doc-signature (entry &optional index named)
  "Format ENTRY, highlighting the argument selected by INDEX or NAMED."
  (when (jai-ts-mode-index-hydrate entry)
    (let* ((params (jai-ts-mode-entry-parameters entry))
           (vararg (seq-position params t (lambda (p _) (nth 2 p))))
           (active (cond ((null index) nil) (named (assoc named params))
                         ((and vararg (>= index vararg)) (nth vararg params))
                         (t (nth index params))))
           (result (jai-ts-mode-entry-result entry)))
      (concat (propertize (jai-ts-mode-entry-name entry) 'face 'font-lock-function-name-face)
              " :: ("
              (mapconcat (lambda (p)
                           (if (eq p active)
                               (propertize (cadr p) 'face 'eldoc-highlight-function-argument)
                             (cadr p))) params ", ")
              ")" (when result (concat " -> " result))))))

(defun jai-ts-mode-doc--format (entry)
  "Format a hydrated ENTRY for documentation."
  (let ((file (jai-ts-mode-entry-file entry)))
    (string-join
     (delq nil
           (list (if (equal (jai-ts-mode-entry-kind entry) "procedure_declaration")
                     (jai-ts-mode-doc-signature entry)
                   (or (jai-ts-mode-entry-display entry) (string-trim (jai-ts-mode-entry-summary entry))))
                 (jai-ts-mode-entry-doc entry)
                 (and file (propertize (file-name-nondirectory file) 'face 'shadow))))
     "\n")))

(defun jai-ts-mode-doc--text (entries)
  "Format ENTRIES only when every overload is still available."
  (when-let* ((details (jai-ts-mode-index-hydrate-entries entries t)))
    (mapconcat #'jai-ts-mode-doc--format details "\n\n")))

(defun jai-ts-mode-doc-at-point ()
  "Return documentation for the Jai identifier at point, or nil.
Look up the complete identifier even at its first character.  The returned
string is independent of the completion UI and retains signature faces."
  (when (and (bound-and-true-p jai-ts-mode-tools-mode) (treesit-parser-list nil 'jai))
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
      (if (eq (char-before) ?.)
          (jai-ts-mode-index-get name (jai-ts-mode-context-at-dot (1- (point)) locals))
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
      (when (buffer-live-p source)
        (with-current-buffer source
          (save-restriction
            (widen)
            (let* ((binding (assoc name positions))
                   (entries
                    (cond
                     ((/= tick (buffer-chars-modified-tick))
                      (and prefix (treesit-parser-list nil 'jai)
                           (jai-ts-mode-doc--refresh name prefix)))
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
