;;; jai-ts-mode-eldoc.el --- Call signatures for Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'eldoc)
(require 'jai-ts-mode-doc)

(defun jai-ts-mode-eldoc--label (start)
  "Read a named argument at START in an incomplete call."
  (save-excursion
    (goto-char start)
    (forward-comment (point-max))
    (when (looking-at "\\(\\(?:\\sw\\|\\s_\\)+\\)\\s-*=\\(?:[^=]\\|\\'\\)")
      (match-string-no-properties 1))))

(defun jai-ts-mode-eldoc--fallback ()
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
                  (let ((start (point)) previous)
                    (while (search-forward "," end t)
                      (let ((s (save-excursion (syntax-ppss (1- (point))))))
                        (when (and (eq (nth 1 s) open) (not (nth 8 s)))
                          (when (eq (char-after) ?,)
                            (throw 'call (list callee nil)))
                          (push (cons (jai-ts-mode-eldoc--label start) t) previous)
                          (setq start (point)))))
                    (throw 'call
                           (list callee (length previous) (jai-ts-mode-eldoc--label start)
                                 (nreverse previous)))))))))))))

(defun jai-ts-mode-eldoc--call ()
  "Use direct argument separators so nested calls and long strings are opaque."
  (let* ((pos (point))
         (node (treesit-node-at (max (point-min) (1- pos)) 'jai))
         (args (treesit-parent-until
                node (lambda (n)
                       (and (equal (treesit-node-type n) "assignment_parameters")
                            (< (treesit-node-start n) pos)
                            (or (< pos (treesit-node-end n))
                                (treesit-node-check n 'has-error))
                            (equal (treesit-node-type (treesit-node-parent n))
                                   "call_expression"))) t)))
    (unless (or (member (treesit-node-type node) '("line_comment" "comment"))
                (and (equal (treesit-node-type node) "block_comment")
                     (< pos (treesit-node-end node))))
      (if (or (null args) (treesit-node-check args 'has-error))
          (jai-ts-mode-eldoc--fallback)
        (let* ((fn (treesit-node-child-by-field-name (treesit-node-parent args) "function"))
               (callee (if (equal (treesit-node-type fn) "member_expression")
                           (treesit-node-child-by-field-name fn "member") fn))
               previous named context)
          (dolist (child (treesit-node-children args))
            (cond
             ((and (equal (treesit-node-type child) ",,") (<= (treesit-node-end child) pos))
              (setq context t))
             ((and (equal (treesit-node-type child) ",") (<= (treesit-node-end child) pos))
              (push (cons named t) previous)
              (setq named nil))
             ((and (equal (treesit-node-type child) "field_initializer")
                   (<= (treesit-node-start child) pos))
              (setq named (jai-ts-mode--identifier (treesit-node-child-by-field-name child "name"))))))
          (when (equal (treesit-node-type callee) "identifier")
            (if context (list callee nil)
              (list callee (length previous) named (nreverse previous)))))))))

(defun jai-ts-mode-eldoc--entries (callee)
  "Collect overloads in the nearest binding scope of CALLEE."
  (let* ((name (jai-ts-mode--identifier callee))
         (locals (jai-ts-mode-visible-locals callee (treesit-node-start callee)))
         (parent (treesit-node-parent callee))
         (member (equal (treesit-node-type parent) "member_expression"))
         (call (if member (treesit-node-parent parent) parent)))
    (seq-filter
     #'jai-ts-mode-doc-callable-p
     (if (equal (treesit-node-type call) "call_expression")
         (jai-ts-mode-targets-call call locals t)
       ;; Unfinished calls can be siblings of local declarations in ERROR.
       (jai-ts-mode-index-hydrate-entries
        (cond (member (jai-ts-mode-types-lookup name callee))
              ((assoc name locals) (jai-ts-mode-types--lookup name nil locals callee))
              (t (or (and (equal (treesit-node-type parent) "ERROR")
                          (jai-ts-mode-local-overloads parent name))
                     (jai-ts-mode-types-lookup name callee))))
        t)))))

(defun jai-ts-mode-eldoc (callback &rest _ignored)
  "Send the enclosing Jai call's signatures and documentation to CALLBACK."
  (let ((jai-ts-mode-index-typing t))
    (save-match-data
      (save-excursion
        (save-restriction
          (widen)
          (when-let* ((call (jai-ts-mode-eldoc--call))
                      (entries (jai-ts-mode-eldoc--entries (car call))))
            (let ((doc (and (not (cdr entries)) (jai-ts-mode-entry-doc (car entries)))))
              (funcall callback
                       (jai-ts-mode-doc--with-comment
                        (mapconcat (lambda (entry)
                                     (apply #'jai-ts-mode-doc-signature entry (cdr call)))
                                   entries "\n")
                        doc))
              t)))))))

(provide 'jai-ts-mode-eldoc)
;;; jai-ts-mode-eldoc.el ends here
