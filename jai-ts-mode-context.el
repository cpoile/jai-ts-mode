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

(defun jai-ts-mode-context--type (type locals)
  "Resolve the explicit TYPE in LOCALS, without pointer dereferencing."
  (when (and type (not (string-prefix-p "*" (treesit-node-text type t))))
    (jai-ts-mode-types--resolve (treesit-node-text type t) nil locals 0)))

(defun jai-ts-mode-context--return (expr)
  "Resolve a single return type in its signature's lexical scope."
  (when-let* ((owner (jai-ts-mode--procedure expr))
              (proc (jai-ts-mode-index-child owner "procedure"))
              (result (treesit-node-child-by-field-name proc "result"))
              (types (seq-remove (lambda (n) (treesit-node-check n 'extra))
                                 (treesit-node-children result t)))
              ((length= types 1))
              (type (car types)))
    (jai-ts-mode-context--type
     (if (equal (treesit-node-type type) "named_return")
         (treesit-node-child-by-field-name type "type") type)
     (jai-ts-mode-visible-locals result (treesit-node-start result)))))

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
      (jai-ts-mode-context--type lhs locals))
     ((and (member owner '("assignment_statement" "binary_expression" "ERROR"))
           (member (treesit-node-type op) '("=" "==" "!="))
           lhs
           ;; Do not infer from a named argument or multi-assignment.
           (not (member (treesit-node-type (jai-ts-mode-context--previous lhs))
                        '("(" ","))))
      (if-let* (((equal (treesit-node-type lhs) "identifier"))
                (id (cdr (assoc (treesit-node-text lhs t) locals)))
                (type (treesit-node-child-by-field-name (treesit-node-parent id) "type")))
          (jai-ts-mode-context--type type (jai-ts-mode-visible-locals id (treesit-node-start id)))
        (jai-ts-mode-types--expression lhs locals 0 0)))
     ((and (member owner '("return_statement" "ERROR"))
           (equal (treesit-node-type op) "return"))
      (jai-ts-mode-context--return expr)))))

(defun jai-ts-mode-context--members (expr locals)
  "Return enum entries expected at EXPR, or nil when uncertain."
  (let ((resolved (jai-ts-mode-context-expected expr locals)))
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
  (let* ((token (treesit-node-at dot 'jai))
         (expr (treesit-node-parent token)))
    (cond
     ((jai-ts-mode-context--literal-p expr)
      (jai-ts-mode-index--table (jai-ts-mode-context--members expr locals)))
     ((equal (treesit-node-type expr) "ERROR")
      ;; In "return .;" the error node contains just the dot.
      (let ((members (jai-ts-mode-context--members
                      (if (= 1 (treesit-node-child-count expr)) expr token) locals)))
        (if members (jai-ts-mode-index--table members)
          (jai-ts-mode-types-at-dot dot locals))))
     (t (jai-ts-mode-types-at-dot dot locals)))))

(provide 'jai-ts-mode-context)
;;; jai-ts-mode-context.el ends here
