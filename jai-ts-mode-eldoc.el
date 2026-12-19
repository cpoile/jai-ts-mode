;;; jai-ts-mode-eldoc.el --- Call signatures for Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'eldoc)
(require 'jai-ts-mode-types)

(defcustom jai-ts-mode-enable-eldoc t
  "Offer call signatures through Eldoc in new Jai buffers."
  :type 'boolean :group 'jai-ts)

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
                  (let ((index 0) (start (point)))
                    (while (search-forward "," end t)
                      (let ((s (save-excursion (syntax-ppss (1- (point))))))
                        (when (and (eq (nth 1 s) open) (not (nth 8 s)))
                          (setq index (1+ index) start (point)))))
                    (goto-char start)
                    (forward-comment (point-max))
                    (throw 'call
                           (list callee index
                                 (when (looking-at "\\(\\(?:\\sw\\|\\s_\\)+\\)\\s-*=\\(?:[^=]\\|\\'\\)")
                                   (match-string-no-properties 1))))))))))))))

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
               (index 0) named)
          (dolist (child (treesit-node-children args))
            (cond
             ((and (equal (treesit-node-type child) ",") (<= (treesit-node-end child) pos))
              (setq index (1+ index) named nil))
             ((and (equal (treesit-node-type child) "field_initializer")
                   (<= (treesit-node-start child) pos))
              (setq named (treesit-node-text (treesit-node-child-by-field-name child "name") t)))))
          (when (equal (treesit-node-type callee) "identifier")
            (list callee index named)))))))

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
  "Collect overloads in the nearest binding scope of CALLEE."
  (let* ((name (treesit-node-text callee t))
         (local (car (jai-ts-mode-local-occurrences callee)))
         (parent (treesit-node-parent callee))
         (scope (cond (local (treesit-node-parent (treesit-node-parent local)))
                      ((equal (treesit-node-type parent) "ERROR") parent)))
         (matches
          (when scope
            (cl-loop for decl in (treesit-node-children scope t)
                     for id = (treesit-node-child-by-field-name decl "name")
                     when (equal name (treesit-node-text id t))
                     collect (jai-ts-mode-index--entry decl id buffer-file-name 'local)))))
    (seq-filter (lambda (e) (equal (jai-ts-mode-entry-kind e) "procedure_declaration"))
                (if (or local matches) matches (jai-ts-mode-types-lookup name callee)))))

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
                       (concat (mapconcat (lambda (entry)
                                            (apply #'jai-ts-mode-eldoc--render entry (cdr call)))
                                          entries "\n")
                               (when doc (concat "\n" doc))))
              t)))))))

(provide 'jai-ts-mode-eldoc)
;;; jai-ts-mode-eldoc.el ends here
