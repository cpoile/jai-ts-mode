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

(defun jai-ts-mode-context--initializer (pos)
  "Read (QUALIFIER . MEMBER) from a direct, untyped initializer at POS."
  (let* ((id (treesit-node-at pos 'jai))
         (decl (treesit-node-parent id))
         (value (if (equal (treesit-node-type decl) "parameter")
                    (jai-ts-mode-index-child decl "member_expression")
                  (jai-ts-mode-index--initializer decl id))))
    (when (and (= pos (treesit-node-start id))
               (not (treesit-node-child-by-field-name decl "type"))
               (equal (treesit-node-type value) "member_expression"))
      (cons (treesit-node-text (treesit-node-child-by-field-name value "object") t)
            (jai-ts-mode--identifier (treesit-node-child-by-field-name value "member"))))))

(defun jai-ts-mode-context--enum-value (entry origin &optional param)
  "Confirm an enum initializer in ENTRY's scope, optionally for PARAM.
Resolve the qualifier independently and verify the selected enum member."
  (when-let* ((offset (if param (nth 4 param) 0))
              (pair (jai-ts-mode-index--read-source
                     entry (lambda () (jai-ts-mode-context--initializer
                                       (+ (jai-ts-mode-index-position entry) offset)))))
              (head (car (nth 1 (and (car pair) (jai-ts-mode-types--type-head (car pair) nil)))))
              ((not (and param (let ((params (jai-ts-mode-entry-parameters entry)))
                                 (or (assoc head params)
                                     (jai-ts-mode-call--binding params head))))))
              (base (jai-ts-mode-context--type (car pair) (jai-ts-mode-types--locals entry)
                                               origin (jai-ts-mode-types--local-node entry)))
              ((seq-some (lambda (e) (and (eq (jai-ts-mode-entry-scope e) 'enum-member)
                                          (equal (jai-ts-mode-entry-name e) (cdr pair))))
                         (car base))))
    base))

(defun jai-ts-mode-context--selected (selected &optional operand locals)
  "Resolve a unique selection in declaration scope before inferring OPERAND."
  (let* ((entry (and (length= (car selected) 1) (jai-ts-mode-index-hydrate (caar selected))))
         (origin (and entry (jai-ts-mode-types--origin entry (cdr selected))))
         (type (and entry (jai-ts-mode-types--declared-type entry))))
    (or (when-let* ((members (and entry (jai-ts-mode-types-inline-enum entry))))
          (cons members origin))
        (and type (jai-ts-mode-context--type type (jai-ts-mode-types--locals entry)
                                             origin (jai-ts-mode-types--local-node entry)))
        (and entry (or (and (not type) (member (jai-ts-mode-entry-kind entry)
                                                '("variable_declaration" "parameter")))
                       (and type (equal (jai-ts-mode-entry-kind entry) "const_declaration")
                            (string-search "." type)))
             (jai-ts-mode-context--enum-value entry origin))
        (and operand (not type) (jai-ts-mode-types--expression operand locals 0 0)))))

(defun jai-ts-mode-context--operand (lhs locals)
  "Prefer the declared type of LHS to its implicitly dereferenced members."
  (let* ((jai-ts-mode-types--views (or jai-ts-mode-types--views (make-hash-table :test #'equal)))
         (base (and (equal (treesit-node-type lhs) "member_expression")
                    (jai-ts-mode-types--expression
                     (treesit-node-child-by-field-name lhs "object") locals 0 0)))
         (selected
          (cond
           (base (jai-ts-mode-types--select-member lhs base))
           ((equal (treesit-node-type lhs) "identifier")
            (jai-ts-mode-types--select (jai-ts-mode--identifier lhs) lhs locals)))))
    (if (and (caar selected) (eq (jai-ts-mode-entry-scope (caar selected)) 'enum-member))
        base
      (jai-ts-mode-context--selected selected lhs locals))))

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

(declare-function jai-ts-mode-targets-call "jai-ts-mode-targets" (call locals &optional partial shared))

(defun jai-ts-mode-context--argument (expr args locals)
  "Resolve the type expected at EXPR in ARGS if all signatures agree."
  (require 'jai-ts-mode-targets)
  (let* ((call (treesit-node-parent args))
         (entries (jai-ts-mode-targets-call call locals (treesit-node-check call 'has-error)))
         (actuals (and entries (jai-ts-mode-call--arguments call expr)))
         (view (and actuals (jai-ts-mode-types--call-view call locals)))
         answers)
    (catch 'unknown
      (dolist (entry entries)
        (unless (and (not (jai-ts-mode-index-branch entry))
                     (not (eq (jai-ts-mode-entry-scope entry) 'member))
                     (member (jai-ts-mode-entry-kind entry)
                             '("procedure_declaration" "struct_declaration" "parameter" "variable_declaration")))
          (throw 'unknown nil))
        (let* ((params (jai-ts-mode-entry-parameters entry))
               (pairs (jai-ts-mode-call--match params actuals))
               (param (unless (eq pairs :invalid)
                        (car (cl-find expr pairs :key #'cdr :test #'treesit-node-eq))))
               (type (nth 3 param))
               (head (and type (car (nth 1 (jai-ts-mode-types--type-head type nil)))))
               (file (jai-ts-mode-entry-file entry))
               (root (jai-ts-mode-index-module-of entry view))
               (origin (when (or root (not (equal file buffer-file-name))) (list 'inside root file))))
          (unless (and param (not (nth 2 param))) (throw 'unknown nil))
          (push (cond
                 ((and (not type) (nth 5 param))
                  (jai-ts-mode-context--enum-value entry origin param))
                 ((or (not head) (string-prefix-p "*" type)) nil)
                 ((or (assoc head params) (jai-ts-mode-call--binding params head))
                  ;; Only an explicit type argument proves an enum.  A value
                  ;; argument can carry implicit pointer indirections.
                  (let ((arg (jai-ts-mode-call-generic entry call type 0)))
                    (when (and (consp arg) (stringp (car arg))
                               (not (string-prefix-p "*" (car arg))))
                      (jai-ts-mode-types--argument arg locals 0 call))))
                 (t (jai-ts-mode-context--type type (jai-ts-mode-types--locals entry)
                                               origin (jai-ts-mode-types--local-node entry))))
                answers)))
      (jai-ts-mode-types--consensus (delete-dups answers)))))

(defun jai-ts-mode-context--field (field locals)
  "Resolve the declared type of a named initializer FIELD."
  (let* ((literal (treesit-node-parent field))
         (base (if (treesit-node-child-by-field-name literal "type")
                   (jai-ts-mode-types--expression literal locals 0 0)
                 (jai-ts-mode-context-expected literal locals)))
         (name (jai-ts-mode--identifier (treesit-node-child-by-field-name field "name"))))
    (jai-ts-mode-context--selected
     (cons (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e))) (car base))
           (or (jai-ts-mode-types--nested-scope base) (cdr base))))))

(defun jai-ts-mode-context-expected (expr locals)
  "Resolve the expected (MEMBERS . NAMESPACE) at EXPR in LOCALS.
A bare dot before a missing semicolon can be a direct child of ERROR.
Use the same neighboring syntax tokens as for a completed literal."
  (let* ((parent (treesit-node-parent expr))
         (owner (treesit-node-type parent))
         (op (jai-ts-mode-context--previous expr))
         (lhs (and op (jai-ts-mode-context--previous op))))
    (cond
     ((member owner '("array_literal" "cast_expression" "parameter"))
      (let ((type (treesit-node-child-by-field-name parent "type")))
        (jai-ts-mode-context--type (treesit-node-text type t) locals nil type)))
     ((equal owner "switch_case")
      (let ((branch (treesit-node-parent parent)))
        (when (member (treesit-node-type branch) '("if_case_statement" "static_if_case_statement"))
          (jai-ts-mode-context--operand (treesit-node-child-by-field-name branch "condition") locals))))
     ((equal owner "assignment_parameters")
      (jai-ts-mode-context--argument expr parent locals))
     ((equal owner "field_initializer")
      (let ((container (treesit-node-parent parent)))
        (pcase (treesit-node-type container)
          ("assignment_parameters" (jai-ts-mode-context--argument expr container locals))
          ("struct_literal" (jai-ts-mode-context--field parent locals)))))
     ((and (equal owner "binary_expression")
           (equal (treesit-node-field-name expr) "left")
           (member (treesit-node-text (treesit-node-child-by-field-name parent "operator") t) '("==" "!=")))
      (jai-ts-mode-context--operand (treesit-node-child-by-field-name parent "right") locals))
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

(defun jai-ts-mode-context--members (expr locals)
  "Return enum entries expected at EXPR in LOCALS, or nil when uncertain.
Bitwise operations on flags and transparent wrappers keep the enum type.
Never propagate the result of a comparison into its operands."
  (let ((parent (treesit-node-parent expr)) peers)
    (while (pcase (treesit-node-type parent)
             ("parenthesized_expression" t)
             ("ifx_expression" (member (treesit-node-field-name expr) '("consequence" "alternative")))
             ("unary_expression"
              (member (treesit-node-text (treesit-node-child-by-field-name parent "operator") t)
                      '("~" "xx")))
             ("binary_expression"
              (member (treesit-node-text (treesit-node-child-by-field-name parent "operator") t)
                      '("|" "&" "^" "~"))))
      (when (equal (treesit-node-type parent) "binary_expression")
        (push (treesit-node-child-by-field-name
               parent (if (equal (treesit-node-field-name expr) "left") "right" "left"))
              peers))
      (setq expr parent parent (treesit-node-parent expr)))
    (let ((resolved (or (jai-ts-mode-context-expected expr locals)
                        (seq-some (lambda (peer) (jai-ts-mode-context--operand peer locals))
                                  peers))))
      ;; A struct may promote enum members via 'using'; it is still a struct.
      (when (seq-every-p (lambda (e) (eq (jai-ts-mode-entry-scope e) 'enum-member))
                         (car resolved))
        (car resolved)))))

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
