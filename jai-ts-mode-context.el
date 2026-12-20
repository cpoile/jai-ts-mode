;;; jai-ts-mode-context.el --- Contextual Jai literals -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:
(require 'jai-ts-mode-types)

(defun jai-ts-mode-context--literal-p (expr)
  "Whether EXPR is a member expression with no explicit receiver."
  (and (equal (treesit-node-type expr) "member_expression")
       (not (treesit-node-child-by-field-name expr "object"))))

(defun jai-ts-mode-context-literal-p (node)
  "Whether NODE names a contextual enum literal."
  (and (equal (treesit-node-field-name node) "member")
       (jai-ts-mode-context--literal-p (treesit-node-parent node))))

(defun jai-ts-mode-context--previous (node)
  "Return the token or expression before NODE, skipping comments."
  (let ((prev (treesit-node-prev-sibling node)))
    (while (and prev (treesit-node-check prev 'extra))
      (setq prev (treesit-node-prev-sibling prev)))
    prev))

(defun jai-ts-mode-context--type (type locals &optional namespace node)
  "Resolve TYPE in LOCALS and NAMESPACE, without pointer dereferencing."
  (when (and type (not (string-prefix-p "*" type)))
    (jai-ts-mode-types--resolve type namespace locals 0 nil node)))

(defun jai-ts-mode-context--operand (lhs locals)
  "Prefer the declared type of LHS to its implicitly dereferenced members."
  (let* ((jai-ts-mode-types--views (or jai-ts-mode-types--views
                                      (make-hash-table :test #'equal)))
         (member (treesit-node-child-by-field-name lhs "member"))
         (selected
          (cond
           (member
            (let ((name (jai-ts-mode--identifier member))
                  (base (jai-ts-mode-types--expression
                         (treesit-node-child-by-field-name lhs "object") locals 0 0)))
              (cons (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e))) (car base))
                    (cdr base))))
           ((equal (treesit-node-type lhs) "identifier")
            (jai-ts-mode-types--select (jai-ts-mode--identifier lhs) lhs locals))))
         (entries (car selected)))
    (if-let* (((length= entries 1))
              (entry (jai-ts-mode-index-hydrate (car entries)))
              (type (jai-ts-mode-entry-type entry)))
        (jai-ts-mode-context--type type (jai-ts-mode-types--locals entry)
                                   (jai-ts-mode-types--origin entry (cdr selected))
                                   (jai-ts-mode-types--local-node entry))
      (jai-ts-mode-types--expression lhs locals 0 0))))

(defun jai-ts-mode-context--signature (expr)
  "Find the signature enclosing EXPR, even in an unfinished procedure."
  (if-let* ((owner (jai-ts-mode--procedure expr)))
      (jai-ts-mode-index-child owner "procedure")
    ;; Without a closing brace the signature and statements can be siblings.
    (when-let* ((err (jai-ts-mode--ancestor expr "ERROR" t)))
      (cl-loop with signature
               for node in (treesit-node-children err t)
               while (< (treesit-node-start node) (treesit-node-start expr))
               when (equal (treesit-node-type node) "procedure")
               do (setq signature node)
               finally return signature))))

(defun jai-ts-mode-context--return (expr)
  "Resolve a single return type in its signature's lexical scope."
  (when-let* ((proc (jai-ts-mode-context--signature expr))
              (result (treesit-node-child-by-field-name proc "result"))
              (types (seq-remove (lambda (n) (treesit-node-check n 'extra))
                                 (treesit-node-children result t)))
              ((length= types 1))
              (type (car types)))
    (jai-ts-mode-context--type
     (treesit-node-text (if (equal (treesit-node-type type) "named_return")
                            (treesit-node-child-by-field-name type "type") type) t)
     (jai-ts-mode-visible-locals result (treesit-node-start result)) nil result)))

(defun jai-ts-mode-context-expected (expr locals)
  "Resolve the expected (MEMBERS . NAMESPACE) at EXPR in LOCALS.
A bare dot before a missing semicolon can be a direct child of ERROR.
Use the same neighboring syntax tokens as for a completed literal."
  (let* ((owner (treesit-node-type (treesit-node-parent expr)))
         (op (jai-ts-mode-context--previous expr))
         (lhs (and op (jai-ts-mode-context--previous op))))
    (cond
     ((and (member owner '("variable_declaration" "const_declaration" "ERROR"))
           (member (treesit-node-type op) '("=" ":"))
           (equal (treesit-node-type lhs) "types"))
      (jai-ts-mode-context--type (treesit-node-text lhs t) locals nil lhs))
     ((and (member owner '("assignment_statement" "binary_expression" "ERROR"))
           (member (treesit-node-type op) '("=" "==" "!=" "|=" "&=" "^=" "~="))
           lhs
           ;; Do not infer from a named argument or multi-assignment.
           (not (and (equal (treesit-node-type op) "=")
                     (member (treesit-node-type (jai-ts-mode-context--previous lhs))
                             '("(" ",")))))
      (jai-ts-mode-context--operand lhs locals))
     ((and (member owner '("return_statement" "ERROR"))
           (equal (treesit-node-type op) "return"))
      (jai-ts-mode-context--return expr)))))

(defun jai-ts-mode-context--outer (expr)
  "Find the expression that provides the type for an enum literal.
Bitwise operations on flags and transparent wrappers keep the enum type.
Never propagate the result of a comparison into its operands."
  (let ((parent (treesit-node-parent expr)))
    (while (pcase (treesit-node-type parent)
             ("parenthesized_expression" t)
             ("ifx_expression" (member (treesit-node-field-name expr) '("consequence" "alternative")))
             ("unary_expression"
              (member (treesit-node-text (treesit-node-child-by-field-name parent "operator") t)
                      '("~" "xx")))
             ("binary_expression"
              (member (treesit-node-text (treesit-node-child-by-field-name parent "operator") t)
                      '("|" "&" "^" "~"))))
      (setq expr parent parent (treesit-node-parent expr)))
    expr))

(defun jai-ts-mode-context--members (expr locals)
  "Return enum entries expected at EXPR, or nil when uncertain."
  (let ((resolved (jai-ts-mode-context-expected (jai-ts-mode-context--outer expr) locals)))
    ;; A struct may promote enum members via 'using'; it is still a struct.
    (when (seq-every-p (lambda (e) (eq (jai-ts-mode-entry-scope e) 'enum-member))
                       (car resolved))
      (car resolved))))

(defun jai-ts-mode-context-targets (name node)
  "Return enum declarations of contextual NAME at NODE."
  (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e)))
              (jai-ts-mode-context--members
               (treesit-node-parent node)
               (jai-ts-mode-visible-locals node (treesit-node-start node)))))

(defun jai-ts-mode-context-at-dot (dot locals)
  "Return contextual or explicit member candidates at DOT in LOCALS."
  (let* ((expr (treesit-node-at dot 'jai))
         (parent (treesit-node-parent expr)))
    ;; A bare dot can absorb the following statement, e.g. ".; print(c)".
    ;; Find the outer expression starting at DOT to recover its operator.
    (while (and parent (= dot (treesit-node-start parent)))
      (setq expr parent parent (treesit-node-parent expr)))
    (if-let* ((members (jai-ts-mode-context--members expr locals)))
        (jai-ts-mode-index--table members)
      (jai-ts-mode-types-at-dot dot locals))))

(defun jai-ts-mode-context-completion (node start locals)
  "Return a member table at START, or nil outside a member context.
An empty table means a member whose receiver could not be resolved.
Prefer the parsed receiver over punctuation, which may be separated
from NODE by alignment whitespace or comments."
  (cond
   ((and (equal (treesit-node-field-name node) "member")
         (= (treesit-node-start node) start))
    (jai-ts-mode-index--table
     (if (jai-ts-mode-context-literal-p node)
         (jai-ts-mode-context--members (treesit-node-parent node) locals)
       (jai-ts-mode-types-member-entries node locals))))
   ((eq (char-before start) ?.)
    (jai-ts-mode-context-at-dot (1- start) locals))))

(provide 'jai-ts-mode-context)
;;; jai-ts-mode-context.el ends here
