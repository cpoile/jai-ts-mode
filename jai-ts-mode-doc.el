;;; jai-ts-mode-doc.el --- Jai signatures and completion documentation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-types)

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
  "Format a hydrated ENTRY for the completion documentation buffer."
  (let ((file (jai-ts-mode-entry-file entry)))
    (string-join
     (delq nil
           (list (if (equal (jai-ts-mode-entry-kind entry) "procedure_declaration")
                     (jai-ts-mode-doc-signature entry)
                   (or (jai-ts-mode-entry-display entry) (string-trim (jai-ts-mode-entry-summary entry))))
                 (jai-ts-mode-entry-doc entry)
                 (and file (propertize (file-name-nondirectory file) 'face 'shadow))))
     "\n")))

(defun jai-ts-mode-doc-provider (table locals)
  "Return a lazy documentation callback for TABLE and LOCALS.
Keep markers instead of parser nodes across edits to the completion prefix."
  (let ((source (current-buffer))
        (positions (mapcar (lambda (b) (cons (car b) (and (cdr b) (copy-marker (treesit-node-start (cdr b)) t))))
                           locals)))
    (lambda (name)
      (when (buffer-live-p source)
        (with-current-buffer source
          (save-restriction
            (widen)
            (let* ((binding (assoc name positions))
                   (entries
                    (if (not binding) (jai-ts-mode-index-get name table)
                      (when-let* ((pos (cdr binding)) ((< pos (point-max)))
                                  (id (treesit-node-at pos 'jai))
                                  ((equal name (treesit-node-text id t))))
                        (jai-ts-mode-types--lookup name nil (list (cons name id)))))))
              (when-let* ((details (jai-ts-mode-index-hydrate-entries entries t)))
                (let ((text (mapconcat #'jai-ts-mode-doc--format details "\n\n")))
                  (with-current-buffer (get-buffer-create " *jai-completion-doc*")
                    (let ((inhibit-read-only t))
                      (erase-buffer)
                      (insert text)
                      (goto-char (point-min)))
                    (current-buffer)))))))))))

(provide 'jai-ts-mode-doc)
;;; jai-ts-mode-doc.el ends here
