;;; jai-ts-mode-call.el --- Jai argument and overload analysis -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:
(require 'jai-ts-mode-index)

(defun jai-ts-mode-call--arguments (call)
  "Read (NAME . EXPRESSION) pairs from CALL, ignoring comments."
  (when-let* ((args (jai-ts-mode-index-child call "assignment_parameters")))
    (cl-loop for arg in (treesit-node-children args t)
             unless (treesit-node-check arg 'extra)
             collect (if (equal (treesit-node-type arg) "field_initializer")
                         (cons (treesit-node-text (treesit-node-child-by-field-name arg "name") t)
                               (treesit-node-child-by-field-name arg "value"))
                       (cons nil arg)))))

(defun jai-ts-mode-call--parameter (params name index)
  (if name (assoc name params)
    (or (seq-find (lambda (p) (nth 2 p)) (seq-take params (1+ index)))
        (nth index params))))

(defun jai-ts-mode-call--known-type (node locals)
  "Return a simple argument type when known without compiler evaluation."
  (pcase (treesit-node-type node)
    ("boolean" "bool") ("string" "string")
    ("integer" 'integer) ("float" 'float)
    ((or "cast_expression" "struct_literal")
     (treesit-node-text (treesit-node-child-by-field-name node "type") t))
    ("identifier"
     (when-let* ((id (cdr (assoc (treesit-node-text node t) locals))))
       (treesit-node-text (treesit-node-child-by-field-name (treesit-node-parent id) "type") t)))))

(defun jai-ts-mode-call--compatible (actual expected)
  "Only discard known conflicts.  Preserve aliases and possible conversions."
  (let ((case-fold-search nil)
        (numeric (rx bos (or "int" "float" "float32" "float64"
                             (seq (any "us") (or "8" "16" "32" "64"))) eos)))
    (or (not actual) (not expected) (equal actual expected)
        (not (or (member expected '("string" "bool")) (string-match-p numeric expected)))
        (cond ((memq actual '(integer float)) (string-match-p numeric expected))
              ((member actual '("string" "bool")) nil)
              ((string-match-p numeric actual) (string-match-p numeric expected))
              (t t)))))

(defun jai-ts-mode-call-filter (entries call locals)
  "Narrow overloaded ENTRIES with known arguments, retaining uncertain cases."
  (if (or (not (cdr entries)) (not (equal (treesit-node-type call) "call_expression"))) entries
    (jai-ts-mode-index-hydrate-entries entries)
    (let ((args (jai-ts-mode-call--arguments call)))
      (or (seq-filter
           (lambda (entry)
             (let ((params (jai-ts-mode-entry-parameters entry)))
               (cl-loop for (name . value) in args for i from 0
                        for p = (jai-ts-mode-call--parameter params name i)
                        always (and p (jai-ts-mode-call--compatible
                                       (jai-ts-mode-call--known-type value locals) (nth 3 p))))))
           entries)
          entries))))

(defun jai-ts-mode-call-generic (entry call result indices)
  "Map a direct polymorphic RESULT to its actual argument and subscript count.
Handle T, *T and []T results bound by $T, *$T and []$T parameters."
  (when (and result (string-match (rx bos (group (* (or "*" "[]"))) (group (+ (any alnum "_"))) eos)
                                  result))
    (let* ((prefix (match-string 1 result))
           (name (match-string 2 result))
           (params (jai-ts-mode-entry-parameters (jai-ts-mode-index-hydrate entry)))
           (wrappers (replace-regexp-in-string (rx "[]") "a" prefix))
           (remaining (substring wrappers (min (length wrappers) indices))))
      (unless (string-match-p "a" remaining)
        (cl-loop for (key . value) in (jai-ts-mode-call--arguments call) for i from 0
                 for param = (jai-ts-mode-call--parameter params key i)
                 for type = (nth 3 param)
                 when (and type (member type (list (concat "$" name) (concat "*$" name)
                                                   (concat "[]$" name))))
                 return (cons value (+ (max 0 (- indices (length wrappers)))
                                       (if (string-prefix-p "$" type) 0 1))))))))

(provide 'jai-ts-mode-call)
;;; jai-ts-mode-call.el ends here
