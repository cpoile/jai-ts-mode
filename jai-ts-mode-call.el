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
  "Verify all ENTRIES before narrowing overloads with known arguments."
  (when (jai-ts-mode-index-hydrate-entries entries t)
    (if (or (not (cdr entries)) (not (equal (treesit-node-type call) "call_expression"))) entries
      (let ((args (jai-ts-mode-call--arguments call)))
        (or (seq-filter
             (lambda (entry)
               (let ((params (jai-ts-mode-entry-parameters entry)))
                 (cl-loop for (name . value) in args for i from 0
                          for p = (jai-ts-mode-call--parameter params name i)
                          always (and p (jai-ts-mode-call--compatible
                                         (jai-ts-mode-call--known-type value locals) (nth 3 p))))))
             entries)
            entries)))))

(defun jai-ts-mode-call--type-pattern (type)
  "Split TYPE into (NAME . WRAPPERS), one character per pointer or array."
  (let ((text (replace-regexp-in-string (rx (+ space)) "" type)))
    (when (string-match (rx bos (group (* (or "*" (seq "[" (* (not (any "]"))) "]"))))
                            (group (? "$") (+ (any alnum "_"))) eos)
                        text)
      (cons (match-string 2 text)
            (replace-regexp-in-string (rx "[" (* (not (any "]"))) "]") "a" (match-string 1 text))))))

(defun jai-ts-mode-call--binding (params name)
  "Find the parameter binding NAME and the depth of its type variable.
Use :type for explicit type arguments, :unresolved for forms like Box($T)."
  (let ((case-fold-search nil)
        (variable (rx "$" (* space) (literal name) (or eos (not (any alnum "_"))))))
    (cl-loop for param in params
             for type = (nth 3 param)
             if (and (equal (car param) name) (string-prefix-p "$" (nth 1 param)))
             return (if (equal type "Type") (cons param :type) :unresolved)
             else if (and type (string-match-p variable type))
             return (let ((pattern (jai-ts-mode-call--type-pattern type)))
                      (if (equal (car pattern) (concat "$" name))
                          (cons param (length (cdr pattern)))
                        :unresolved)))))

(defun jai-ts-mode-call--type-argument (node)
  "Return the type spelling at NODE, without evaluating it as a value."
  (while (equal (treesit-node-type node) "parenthesized_expression")
    (setq node (treesit-node-child node 0 t)))
  (when (equal (treesit-node-type node) "directive_type")
    (setq node (jai-ts-mode-index-child node "types")))
  (treesit-node-text node t))

(defun jai-ts-mode-call-generic (entry call result indices)
  "Map a polymorphic RESULT to (ARGUMENT . SUBSCRIPTS) at CALL.
ARGUMENT is a type spelling for $T: Type, an expression node otherwise.
Return nil for a concrete return and :unresolved for a type variable
that cannot yield members.  Never look up such a variable as a global."
  (when-let* ((result)
              (params (jai-ts-mode-entry-parameters entry))
              (pattern (jai-ts-mode-call--type-pattern result))
              (binding (jai-ts-mode-call--binding params (car pattern))))
    (let* ((wrappers (cdr pattern))
           (consumed (min (length wrappers) indices)))
      (or (and (consp binding)
               ;; Remaining pointers are transparent to member access.
               (not (string-match-p "a" wrappers consumed))
               (cl-loop for (key . value) in (jai-ts-mode-call--arguments call) for i from 0
                        when (and value (eq (car binding) (jai-ts-mode-call--parameter params key i)))
                        return (if (eq (cdr binding) :type)
                                   (when-let* ((type (jai-ts-mode-call--type-argument value)))
                                     (cons type (- indices consumed)))
                                 (cons value (+ (- indices consumed) (cdr binding))))))
          :unresolved))))

(provide 'jai-ts-mode-call)
;;; jai-ts-mode-call.el ends here
