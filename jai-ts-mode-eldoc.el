;;; jai-ts-mode-eldoc.el --- Call signatures for Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'eldoc)
(require 'jai-ts-mode-index)

(defcustom jai-ts-mode-enable-eldoc t
  "Offer call signatures through Eldoc in new Jai buffers."
  :type 'boolean :group 'jai-ts)

(defun jai-ts-mode-eldoc--call ()
  "Find the nearest enclosing call and its current argument.
Use delimiter state even when an unfinished call parses as an ERROR."
  (let* ((end (point)) (state (syntax-ppss)) (opens (reverse (nth 9 state))))
    (unless (nth 4 state)
      (catch 'call
        (dolist (open opens)
          (when (eq (char-after open) ?\()
            (goto-char open)
            (skip-chars-backward " \t\n")
            (let ((finish (point)))
              (skip-syntax-backward "w_")
              (let ((callee (treesit-node-at (point) 'jai)))
                (when (and (< (point) finish)
                           (equal (treesit-node-type callee) "identifier")
                           (= (treesit-node-end callee) finish))
                  (goto-char (1+ open))
                  (let ((index 0) (start (point)))
                    (while (search-forward "," end t)
                      (let ((s (save-excursion (syntax-ppss (1- (point))))))
                        (when (and (eq (nth 1 s) open) (not (nth 8 s)))
                          (setq index (1+ index) start (point)))))
                    (goto-char start)
                    (skip-chars-forward " \t\n")
                    (throw 'call
                           (list callee index
                                 (when (looking-at "\\(\\(?:\\sw\\|\\s_\\)+\\)\\s-*=\\(?:[^=]\\|\\'\\)")
                                   (match-string-no-properties 1))))))))))))))

(defun jai-ts-mode-eldoc--render (entry index named)
  "Format ENTRY, highlighting the argument selected by INDEX or NAMED."
  (let* ((params (jai-ts-mode-entry-parameters entry))
         (vararg (seq-position params t (lambda (p _) (nth 2 p))))
         (active (cond (named (assoc named params))
                       ((and vararg (>= index vararg)) (nth vararg params))
                       (t (nth index params))))
         (result (jai-ts-mode-entry-result entry)))
    (concat (propertize (jai-ts-mode-entry-name entry) 'face 'font-lock-function-name-face)
            " :: ("
            (mapconcat (lambda (p)
                         (if (eq p active)
                             (propertize (cadr p) 'face 'eldoc-highlight-function-argument)
                           (cadr p))) params ", ")
            ")" (when result (concat " -> " result)))))

(defun jai-ts-mode-eldoc--entries (callee)
  (if-let* ((local (car (jai-ts-mode-local-occurrences callee))))
      (let ((decl (treesit-node-parent local)))
        (when (equal (treesit-node-type decl) "procedure_declaration")
          (list (jai-ts-mode-index--entry decl local buffer-file-name 'local))))
    (seq-filter (lambda (e) (equal (jai-ts-mode-entry-kind e) "procedure_declaration"))
                (jai-ts-mode-index-lookup (treesit-node-text callee t) callee))))

(defun jai-ts-mode-eldoc (callback &rest _ignored)
  "Send the enclosing Jai call's signatures and documentation to CALLBACK."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (when-let* ((call (jai-ts-mode-eldoc--call))
                    (entries (jai-ts-mode-eldoc--entries (car call))))
          (let ((doc (and (not (cdr entries)) (jai-ts-mode-entry-doc (car entries)))))
            (funcall callback
                     (concat (mapconcat (lambda (entry)
                                          (apply #'jai-ts-mode-eldoc--render entry (cdr call)))
                                        entries "\n")
                             (when doc (concat "\n" doc))))
            t))))))

(provide 'jai-ts-mode-eldoc)
;;; jai-ts-mode-eldoc.el ends here
