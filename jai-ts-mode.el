;;; jai-ts-mode.el --- Jai Lang Major Mode for Emacs -*- lexical-binding: t -*-

;; TODO: fix all this preamble
;; Author: Christopher Poile
;; URL: https://github.com/cpoile/jai-ts-mode
;; Keywords: jai languages tree-sitter
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; License:

;; MIT License
;;
;; Copyright (c) 2025 Christopher Poile
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;;; Commentary:

;; Powered by Emacs >= 29 and tree-sitter this major mode provides
;; syntax highlighting, indentation, imenu, and structural navigation for Jai.
;; jai-ts-mode is built against https://github.com/cpoile/tree-sitter-jai

;; Much of the structure of this code is based on valignatev's jai-mode (thank you!)
;; https://github.com/valignatev/jai-mode/blob/master/jai-mode.el
;; And the odin-ts-mode by Sampie159 (thank you!)
;; https://github.com/Sampie159/odin-ts-mode

;;; Code:

(require 'compile)
(require 'seq)
(require 'treesit)

(defgroup jai-ts nil
  "Major mode for editing jai files."
  :prefix "jai-ts-"
  :group 'languages)

(defcustom jai-ts-mode-enable-xref t
  "Whether to install the built-in xref backend in new Jai buffers."
  :type 'boolean
  :group 'jai-ts)

(declare-function jai-ts-mode-xref-backend "jai-ts-mode-xref" ())
;; Also support loading the checkout directly with `load-file'.
(let ((load-path (if load-file-name
                     (cons (file-name-directory load-file-name) load-path)
                   load-path)))
  (require 'jai-ts-mode-xref))

(defcustom jai-ts-mode-hook nil
  "Hook run after entering `jai-ts-mode`."
  :version "29.1"
  :type 'symbol
  :group 'jai)

(defcustom jai-ts-mode-indent-offset 4
  "Number of spaces for each indentation step in `jai-ts-mode'."
  :version "29.1"
  :type 'integer
  :safe 'integerp
  :group 'jai)

(defconst jai-ts-mode--syntax-table ;; shamelessly stolen directly from jai-mode
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)

    ;; additional symbols
    (modify-syntax-entry ?_ "w" table)
    ;; Polymorphic prefixes are separate tokens from the identifier.
    (modify-syntax-entry ?$ "." table)

    ;; NOTE:  Make _ not part of word syntax (i.e., treat _ as a subword boundary) by adding this to your init.el:
    ;;(modify-syntax-entry ?_ "_" jai-ts-mode--syntax-table)

    (modify-syntax-entry ?' "." table)
    (modify-syntax-entry ?: "." table)
    (modify-syntax-entry ?+  "." table)
    (modify-syntax-entry ?-  "." table)
    (modify-syntax-entry ?%  "." table)
    (modify-syntax-entry ?&  "." table)
    (modify-syntax-entry ?|  "." table)
    (modify-syntax-entry ?^  "." table)
    (modify-syntax-entry ?!  "." table)
    (modify-syntax-entry ?=  "." table)
    (modify-syntax-entry ?<  "." table)
    (modify-syntax-entry ?>  "." table)
    (modify-syntax-entry ??  "." table)

    ;; Modify some syntax entries to allow nested block comments
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23n" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\^m "> b" table)

    table)
  "Syntax table for `jai-ts-mode`.")

(defun jai-ts-mode--type-name (node)
  "Return the name of NODE with type face applied."
  (let ((name (treesit-node-text
               (treesit-node-child-by-field-name node "name")
               t)))
    (propertize name 'face 'font-lock-type-face)))

(defun jai-ts-mode--proc-signature (node)
  "Return the full signature for a procedure NODE.
Returns a string like `name :: (arg: type) -> return_type`."
  (let* ((name (treesit-node-text
                (treesit-node-child-by-field-name node "name")
                t))
         (proc (treesit-search-subtree node "procedure"))
         (params (or (treesit-search-subtree proc "named_parameters")
                     (treesit-search-subtree proc "assignment_parameters")))
         (returns (treesit-search-subtree proc "procedure_returns")))
    (concat (propertize name 'face 'font-lock-function-name-face)
            (if params
                (concat " :: " (treesit-node-text params t))
              " :: ()")
            (when returns
              (concat " -> " (treesit-node-text returns t))))))

(defcustom jai-ts-mode-imenu-settings
  `((nil "\\`procedure_declaration\\'" nil jai-ts-mode--proc-signature)
    (nil "\\`struct_declaration\\'" nil jai-ts-mode--type-name)
    (nil "\\`enum_declaration\\'" nil jai-ts-mode--type-name)
    (nil "\\`const_declaration\\'" nil jai-ts-mode--type-name))
  "Imenu settings for `jai-ts-mode`.
Reorder this list to change how categories appear in imenu.
Use nil instead of a string for flat (ungrouped) display sorted by position.
Each entry is (CATEGORY REGEXP PRED NAME-FN)."
  :type '(repeat (list (choice (const nil) string) string (choice (const nil) function) function))
  :group 'jai-ts)

(defun jai-ts-mode--enclosing-static-if (position)
  "Return the outermost `static_if_statement' around POSITION, or nil."
  (when (and (>= position (point-min)) (<= position (point-max)))
    (let ((node (treesit-node-at position 'jai))
          (found nil))
      (while node
        (when (string= (treesit-node-type node) "static_if_statement")
          (setq found node))
        (setq node (treesit-node-parent node)))
      found)))

(defvar jit-lock-start)
(defvar jit-lock-end)

(defun jai-ts-mode--extend-font-lock-region-for-static-if (start end _old-length)
  "Extend fontification around a `#if' containing START through END.
Used on `jit-lock-after-change-extend-region-functions' so editing a
`#if false' / `#if true' condition immediately updates its branches."
  (dolist (position (list start (max start (1- end)) (1- start)))
    (when-let* ((node (jai-ts-mode--enclosing-static-if position)))
      (setq jit-lock-start (min jit-lock-start (treesit-node-start node))
            jit-lock-end (max jit-lock-end (treesit-node-end node))))))

;; NOTE: still working on these, correcting them as I encounter annoyances.
(defvar jai-ts-mode--indent-rules
  `((jai
     ;;((parent-is "source_file") column-0 0)
     ((node-is ")") parent-bol 0)
     ((node-is "]") parent-bol 0)
     ((node-is "}") parent-bol 0)
     ((node-is "else_clause") parent-bol 0)
     ((parent-is "block") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "asm_body") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "array_literal") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "struct_literal") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "anonymous_struct_literal") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "if_case_statement") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "static_if_case_statement") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "switch_case") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "if_statement") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "static_if_statement") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "else_clause") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "for_statement") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "while_statement") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "named_parameters") parent-bol jai-ts-mode-indent-offset)
     ((match nil "assignment_parameters" nil 1 1) standalone-parent jai-ts-mode-indent-offset)
     ((match ")" "assignment_parameters" nil nil nil) standalone-parent 0)
     ((match nil "assignment_parameters" nil 2 nil) (nth-sibling 1) 0)
     ((parent-is "variable_declaration") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "struct_declaration") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "enum_declaration") parent-bol jai-ts-mode-indent-offset)
     ((parent-is "const_declaration") parent-bol jai-ts-mode-indent-offset)
     (no-node parent-bol 0)))
  "Tree-sitter indent rules for `jai-ts-mode'.")

(defvar jai-ts-mode--font-lock-rules
  (treesit-font-lock-rules
   :language 'jai :feature 'comment
   '([(comment) (block_comment)] @font-lock-comment-face)
   :language 'jai :feature 'string
   '([(string) (heredoc_body)] @font-lock-string-face)
   :language 'jai :feature 'type
   '((types (identifier) @font-lock-type-face)
     (struct_declaration name: (identifier) @font-lock-type-face)
     (enum_declaration name: (identifier) @font-lock-type-face)
     (struct_literal type: (identifier) @font-lock-type-face)
     (array_literal type: (identifier) @font-lock-type-face)
     (const_declaration name: (identifier) @font-lock-type-face))
   :language 'jai :feature 'preprocessor
   '([(compiler_directive) "#string"] @font-lock-preprocessor-face)
   :language 'jai :feature 'function
   '((procedure_declaration name: (identifier) @font-lock-function-name-face)
     (call_expression function: (identifier) @font-lock-function-call-face)
     (call_expression function: (member_expression "." (identifier) @font-lock-function-call-face)))
   :language 'jai :feature 'keyword
   '(["return" "for" "while" "using" "defer" "case" "push_context" "cast"
      "inline" "enum_flags" "enum" "struct" "union" "if"] @font-lock-keyword-face
     ("else") @font-lock-operator-face)
   :language 'jai :feature 'pointer-operator
   '((pointer_type "*" @font-lock-operator-face)
     (postfix_dereference) @font-lock-operator-face
     (for_statement "*" @font-lock-operator-face))
   :language 'jai :feature 'operator
   '(["+" "-" "/" "==" "!=" "<=" ">=" "<" ">" "+=" "-=" "=" ":"] @font-lock-operator-face)
   :language 'jai :feature 'punctuation
   '(["(" ")" "[" "]" "{" "}" ";"] @font-lock-punctuation-face
     (array_literal "," @font-lock-punctuation-face)
     (assignment_parameters "," @font-lock-punctuation-face)
     (array_type ".." @font-lock-punctuation-face))
   :language 'jai :feature 'number
   '([(float) (integer)] @font-lock-number-face)
   :language 'jai :feature 'constant
   '([(boolean) (null)] @font-lock-constant-face))
  "Queries shared by the structural, editor, and earlier parsers.")

(defconst jai-ts-mode--structural-queries
  '((comment
     (static_if_statement condition: (boolean "false") consequence: (block) @font-lock-comment-face)
     (static_if_statement condition: (boolean "true") alternative: (block) @font-lock-comment-face))
    (function
     (procedure_declaration name: (operator_name) @font-lock-function-name-face))
    (keyword
     ["ifx" "break" "continue" "remove" "no_inline" "interface" "operator"] @font-lock-keyword-face
     ["then" "xx"] @font-lock-operator-face
     (push_context_statement "," (identifier) @font-lock-keyword-face)
     (scope_modifier (identifier) @font-lock-keyword-face)
     (return_statement "," (identifier) @font-lock-keyword-face)
     (using_prefix "," (identifier) @font-lock-keyword-face))
    (type
     (member_type member: (identifier) @font-lock-type-face)
     (parameterized_type (identifier) @font-lock-type-face)
     (polymorphic_type (identifier) @font-lock-type-face)
     (tagged_union_kind name: (identifier) @font-lock-variable-name-face))
    (pointer-operator
     (for_modifier operator: ["*=" "<="] @font-lock-operator-face)
     (unary_expression operator: ["*" "<<"] @font-lock-operator-face))
    (operator
     ["*" "%" "&" "&~" "|" "^" "~" "!" "&&" "||" "<<" ">>" "<<<" ">>>" "==="
      "->" "=>" ".." "*=" "/=" "%=" "&=" "|=" "^=" "<<=" ">>=" "<<<=" ">>>=" "&&=" "||="]
     @font-lock-operator-face)
    (constant
     (uninitialized) @font-lock-constant-face)
    (punctuation
     [".{" ".[" "::" ",,"] @font-lock-punctuation-face))
  "Queries specific to the full structural grammar.")

(defconst jai-ts-mode--editor-queries
  '((comment
     (static_if_statement (boolean "false") consequence: (block) @font-lock-comment-face)
     (static_if_statement (boolean "true") alternative: (block) @font-lock-comment-face))
    (function
     (procedure_declaration name: "operator" @font-lock-function-name-face))
    (keyword
     ((keyword) @font-lock-operator-face
      (:match "\\`\\(?:then\\|else\\|xx\\)\\'" @font-lock-operator-face))
     (keyword) @font-lock-keyword-face
     ["scope" "invoker" "macro_constant" "defer_pop" "only" "except" "map" "no_inline"]
     @font-lock-keyword-face)
    (type
     (parameterized_type (identifier) @font-lock-type-face)
     (polymorphic_type (identifier) @font-lock-type-face)
     (tagged_union_kind (identifier) @font-lock-variable-name-face))
    (pointer-operator
     (for_modifier operator: ["*=" "<="] @font-lock-operator-face)
     ("*") @font-lock-operator-face)
    (operator ("~") @font-lock-operator-face))
  "Queries specific to the structural editor grammar.")

(defconst jai-ts-mode--legacy-queries
  '((comment
     (static_if_statement
      (if_statement_condition_and_consequence
       (if_condition (boolean "false"))
       consequence: (statement (block (statement) @font-lock-comment-face))))
     (static_if_statement
      (if_statement_condition_and_consequence
       (if_condition (boolean "true"))
       alternative: (else_clause (statement (block (statement) @font-lock-comment-face))))))
    (function
     (procedure_declaration name: "operator" @font-lock-function-name-face))
    (type
     (array_type (identifier) @font-lock-type-face)
     (identifier_type (identifier) @font-lock-type-face)
     (member_type (identifier) @font-lock-type-face))
    (preprocessor (type_literal "#type" @font-lock-preprocessor-face))
    (keyword
     ["break" "continue" "ifx"] @font-lock-keyword-face
     ["then" "xx"] @font-lock-operator-face)
    (pointer-operator
     (address "*" @font-lock-operator-face)
     (pointer_expression operator: "<<" @font-lock-operator-face))
    (keyword ["scope" "invoker" "macro_constant"] @font-lock-keyword-face)
    (keyword ("defer_pop") @font-lock-keyword-face)
    (keyword ["only" "except" "map"] @font-lock-keyword-face)
    (operator (binary_expression "~" @font-lock-operator-face))
    (pointer-operator (for_modifier operator: ["*=" "<="] @font-lock-operator-face)))
  "Queries for previous parsers, which gained features at different times.")

(defvar jai-ts-mode--cached-rules nil)

(defun jai-ts-mode--rules ()
  "Select and cache the queries for the installed parser."
  (or jai-ts-mode--cached-rules
      (let* ((structural (condition-case nil
                             (treesit-query-compile 'jai '((operator_name)) t)
                           (treesit-query-error nil)))
             (editor (and (not structural)
                          (condition-case nil
                              (treesit-query-compile 'jai '((field_initializer)) t)
                            (treesit-query-error nil))))
             (queries (cond (structural jai-ts-mode--structural-queries)
                            (editor jai-ts-mode--editor-queries)
                            (t jai-ts-mode--legacy-queries)))
             (strict (or structural editor))
             (rules nil))
        (dolist (spec queries)
          (condition-case err
              (setq rules
                    (append rules
                            (treesit-font-lock-rules
                             :language 'jai :feature (car spec)
                             (treesit-query-compile 'jai (cdr spec) t))))
            (treesit-query-error
             ;; Some intermediate legacy parsers lack individual modifiers.
             (when strict (signal (car err) (cdr err))))))
        (setq jai-ts-mode--cached-rules (append rules jai-ts-mode--font-lock-rules)))))

(defun jai-ts-mode-declaration-name-p (node)
  "Return non-nil when NODE introduces a name in Jai."
  (when (equal (treesit-node-type node) "identifier")
    (let ((parent (treesit-node-parent node)))
      (pcase (treesit-node-type parent)
        ((or "procedure_declaration" "struct_declaration" "enum_declaration"
             "const_declaration" "variable_declaration" "parameter"
             "named_return" "tagged_union_kind")
         (equal (treesit-node-field-name node) "name"))
        ((or "iterator_binding" "polymorphic_type") t)
        ("expression_statement"
         ;; Bare enum members parse as statements in the enum's block.
         (let ((block (treesit-node-parent parent)))
           (and (equal (treesit-node-type block) "block")
                (member (treesit-node-type (treesit-node-parent block))
                        '("enum_declaration" "enum_type")))))))))

(defun jai-ts-mode-source-directive (node)
  "Return (KIND PATH) for a literal source import or load at NODE.
KIND is one of module, dir, file or load.  Ignore string imports,
library directives and arguments passed to parameterized modules."
  (when-let* (((not (treesit-node-check node 'extra)))
              (import (treesit-parent-until node (rx bos "import" eos) t))
              (children (seq-remove (lambda (child) (treesit-node-check child 'extra))
                                    (treesit-node-children import t)))
              (directive (treesit-node-text (pop children) t)))
    (let (modifiers)
      (while (equal (treesit-node-type (car children)) "identifier")
        (push (treesit-node-text (pop children) t) modifiers))
      (when-let* ((literal (car children))
                  ((equal (treesit-node-type literal) "string"))
                  ((or (treesit-node-eq node import)
                       (<= (treesit-node-end node) (treesit-node-end literal))))
                  (kind (cond ((equal directive "#load") 'load)
                              ((not (equal directive "#import")) nil)
                              ((member "string" modifiers) nil)
                              ((member "file" modifiers) 'file)
                              ((member "dir" modifiers) 'dir)
                              (t 'module)))
                  (text (treesit-node-text literal t))
                  ((and (> (length text) 2) (string-suffix-p "\"" text))))
        (list kind (substring text 1 -1))))))

(defun jai-ts-mode-source-index ()
  "Collect file-scope declarations and source dependencies.
Return (NAMES . IMPORTS).  NAMES pairs each name with its position,
and IMPORTS pairs an optional namespace with a source directive."
  (let ((pending (treesit-node-children (treesit-buffer-root-node 'jai) t))
        names imports)
    (while pending
      (let* ((node (pop pending))
             (kind (treesit-node-type node)))
        (cond
         ((member kind '("static_if_statement" "block" "expression_statement"))
          (setq pending (append (treesit-node-children node t) pending)))
         ((equal kind "import")
          (when-let* ((spec (jai-ts-mode-source-directive node)))
            (push (cons nil spec) imports)))
         ((member kind '("procedure_declaration" "variable_declaration"
                         "const_declaration" "enum_declaration" "struct_declaration"))
          (dolist (child (treesit-node-children node t))
            (when (jai-ts-mode-declaration-name-p child)
              (push (cons (treesit-node-text child t) (treesit-node-start child)) names)))
          (when-let* ((value (treesit-node-child-by-field-name node "value"))
                      ((equal (treesit-node-type value) "import"))
                      (spec (jai-ts-mode-source-directive value))
                      (name (treesit-node-child-by-field-name node "name")))
            (push (cons (treesit-node-text name t) spec) imports))))))
    (cons (nreverse names) (nreverse imports))))

(defun jai-ts-mode--enclosing-procedure (node)
  "Return the nearest procedure with its body, stopping at type boundaries."
  (let ((owner (treesit-parent-until
                node (rx bos (or "procedure_declaration" "procedure_literal"
                                  "struct_declaration" "enum_declaration"
                                  "struct_type" "enum_type") eos))))
    (and owner (member (treesit-node-type owner)
                       '("procedure_declaration" "procedure_literal"))
         owner)))

(defun jai-ts-mode--binding-procedure (node)
  "Return the procedure whose bindings can resolve NODE.
A nested procedure's own name belongs to the surrounding block.  Include
recursive uses of that name, but keep other nested bindings isolated."
  (when-let* ((proc (jai-ts-mode--enclosing-procedure node)))
    (if (and (equal (treesit-node-type proc) "procedure_declaration")
             (equal (treesit-node-type (treesit-node-parent proc)) "block")
             (equal (treesit-node-text node t)
                    (treesit-node-text (treesit-node-child-by-field-name proc "name") t)))
        (jai-ts-mode--enclosing-procedure proc)
      proc)))

(defun jai-ts-mode--local-range (node)
  "Return the scope of binding NODE as a half-open range."
  (let* ((decl (treesit-node-parent node))
         (owner (treesit-node-parent decl)))
    (pcase (treesit-node-type decl)
      ((or "variable_declaration" "const_declaration")
       ;; An initializer can still refer to the outer binding.
       (when (equal (treesit-node-type owner) "block")
         (cons (treesit-node-end decl) (treesit-node-end owner))))
      ("procedure_declaration"
       (when (equal (treesit-node-type owner) "block")
         (cons (treesit-node-end node) (treesit-node-end owner))))
      ("iterator_binding"
       (when-let* ((body (treesit-node-child-by-field-name owner "body")))
         (cons (treesit-node-start body) (treesit-node-end body))))
      ((or "parameter" "named_return" "polymorphic_type")
       (when-let* ((signature (treesit-parent-until decl (rx bos "procedure" eos)))
                   (proc (treesit-node-parent signature))
                   ((member (treesit-node-type proc) '("procedure_declaration" "procedure_literal"))))
         (cons (treesit-node-end decl) (treesit-node-end proc)))))))

(defun jai-ts-mode-local-occurrences (node)
  "Return (DECLARATION . USES) for a lexical local at NODE, or nil.
Resolve only plain identifiers in the same procedure.  Leave members,
argument labels, globals and unresolved names to other backends."
  (when-let* (((equal (treesit-node-type node) "identifier"))
              (proc (jai-ts-mode--binding-procedure node))
              (name (treesit-node-text node t))
              (matches (treesit-query-capture
                        proc `(((identifier) @id (:equal @id ,name))) nil nil t)))
    (let (bindings target)
      ;; Walk matches in source order.  An inner binding wins only while
      ;; inside its range, including for single-statement loop bodies.
      (dolist (id matches)
        (when (treesit-node-eq (jai-ts-mode--binding-procedure id) proc)
          (let ((pos (treesit-node-start id))
                (parent (treesit-node-parent id)))
            (cond
             ((jai-ts-mode-declaration-name-p id)
              (when-let* ((range (jai-ts-mode--local-range id)))
                (push (list range id) bindings)
                (when (treesit-node-eq id node) (setq target (cdar bindings)))))
             ((not (or (equal (treesit-node-field-name id) "member")
                       (and (equal (treesit-node-type parent) "field_initializer")
                            (equal (treesit-node-field-name id) "name"))))
              (when-let* ((binding (seq-find
                                    (lambda (b) (and (<= (caar b) pos)
                                                     (< pos (cdar b))))
                                    bindings))
                          (group (cdr binding)))
                (push id (cdr group))
                (when (treesit-node-eq id node) (setq target group))))))))
      (when target (cons (car target) (nreverse (cdr target)))))))

(defconst jai-ts-mode--defun-function-type-list
  '("procedure_declaration"
    "struct_declaration"
    "enum_declaration"
    ;; NOTE: not using const_declaration so a constant doesn't become a topsy
    ;; header and block the enclosing function's name in the topsy header.
    ;; Uncomment if you want to have consts be a target for next/prev-defun
    ;; "const_declaration"
    )
  "List of tree-sitter node types considered as defuns in Jai mode.")

;;;###autoload
(define-derived-mode jai-ts-mode prog-mode "jai"
  "Major mode for editing jai files, powered by tree-sitter."
  :group 'jai
  :syntax-table jai-ts-mode--syntax-table

  (setq-local font-lock-defaults nil)
  (when (treesit-ready-p 'jai)
    (treesit-parser-create 'jai)

    ;; Comments.
    (setq-local comment-start "// ")
    (setq-local comment-end "")
    (setq-local comment-start-skip (rx "//" (* (syntax whitespace))))

    ;; FIXME: this breaks which-fun:
    ;;(setq-local treesit-defun-name-function #'jai-ts-mode--proc-name)
    (setq-local treesit-defun-name-function nil)

    ;; Imenu.
    (setq-local treesit-simple-imenu-settings jai-ts-mode-imenu-settings)

    ;; Indent.
    (setq-local indent-tabs-mode nil
                treesit-simple-indent-rules jai-ts-mode--indent-rules
                which-func-functions nil)

    ;; Electric
    (setq-local electric-indent-chars
                (append "{}()" electric-indent-chars))

    ;; Font-lock
    (setq-local treesit-font-lock-settings (jai-ts-mode--rules))
    (setq-local treesit-font-lock-feature-list
                '((comment string)
                  (type keyword number constant pointer-operator)
                  (preprocessor function punctuation))) ;; add operator here if you want those highlighted

    ;; Navigation (keep the same declaration boundaries across Emacs versions)
    (let ((definitions
           (concat "\\`" (regexp-opt jai-ts-mode--defun-function-type-list) "\\'")))
      (setq-local treesit-defun-type-regexp definitions)
      (when (boundp 'treesit-thing-settings)
        (setq-local treesit-thing-settings
                    `((jai
                       (defun ,definitions)
                       (sexp (and named
                                  (not ,(rx bos (or "comment" "block_comment"
                                                    "block" "asm_body")
                                            eos))))
                       ;; List nodes must start and end at their delimiters.
                       (list ,(rx bos (or "block"
                                          "named_parameters"
                                          "assignment_parameters"
                                          "parenthesized_expression"
                                          "parenthesized_type"
                                          "anonymous_struct_literal")
                                  eos))
                       (sentence ,(rx (or "_statement" "_declaration"
                                          "_directive" "_clause"
                                          "mixed_assignment" "switch_case"
                                          "tagged_union_binding")
                                      eos)))))))

    (treesit-major-mode-setup)
    (when jai-ts-mode-enable-xref
      (add-hook 'xref-backend-functions #'jai-ts-mode-xref-backend nil t))
    (add-hook 'jit-lock-after-change-extend-region-functions
              #'jai-ts-mode--extend-font-lock-region-for-static-if nil t)))

;;;###autoload
(when (treesit-ready-p 'jai)
  (add-to-list 'auto-mode-alist '("\\.jai\\'" . jai-ts-mode)))

;; to reset to nothing:
;;(unload-feature 'jai-ts-mode t)

(defconst jai-ts-mode-error-regexp
  "^\\([^ \n:]+.*\.jai\\):\\([0-9]+\\),\\([0-9]+\\):")
(push `(jai ,jai-ts-mode-error-regexp 1 2 3 2) compilation-error-regexp-alist-alist)
(push 'jai compilation-error-regexp-alist)

(defun jai-ts-mode--matching-brace ()
  "Jump to matching { or (."
  (interactive)
  (push-mark)
  (if (or (= (char-before) ?\}) (= (char-before) ?\)))
      (backward-sexp)
    (if (or (= (char-after) ?\{) (= (char-after) ?\())
        (forward-sexp)
      (if (or (= (char-before) ?\{) (= (char-before) ?\())
          (progn (backward-char)
                 (forward-sexp))
        (backward-up-list)))))

(defun jai-ts-mode--every-line-has-symbol (beg end symbol)
  "Check if every line in the region defined by BEG and END contains symbol."
  (interactive "r")
  (let ((result t)
        (current-line-has-symbol nil))
    (save-excursion
      (goto-char beg)
      (while (and result (< (point) end))
        (setq current-line-has-symbol (string-match-p symbol (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
        (unless current-line-has-symbol
          (setq result nil))
        (forward-line 1)))
    result))

(defun jai-ts-mode--align-struct ()
  "Align structs, right in the colon.
If there's a region active, align that. If there's a `:=' then
align with the := at the end, not at the beginning."
  (interactive)
  (let ((cmd '(cond ((eq t (jai-ts-mode--every-line-has-symbol (region-beginning) (region-end) "::"))
                    (align-regexp (region-beginning) (region-end) "\\(\\s-*\\):"))
                   ((string-match-p (regexp-quote ":=") (buffer-substring (region-beginning) (region-end)))
                    (align-regexp (region-beginning) (region-end) "\\(\\s-*\\):+=?\\(\\s-*\\)" 1 1))
                   (t
                    (align-regexp (region-beginning) (region-end) ":+\\(\\s-*\\)" 1 1)))))
    (if (region-active-p)
        (eval cmd)
      (save-excursion
        (jai-ts-mode--matching-brace)
        (forward-line 1)
        (let ((begin (point)))
          (jai-ts-mode--matching-brace)
          (jai-ts-mode--matching-brace)
          (beginning-of-line)
          (set-mark (point))
          (goto-char begin)
          (eval cmd)
          (deactivate-mark))))))

(defun jai-ts-mode--prev-defun (&optional arg)
  "Move back ARG definitions, or forward if ARG is negative."
  (interactive "p")
  (beginning-of-defun (or arg 1))
  (back-to-indentation))

(defun jai-ts-mode--next-defun ()
  "Go to next proc."
  (interactive)
  (jai-ts-mode--prev-defun -1))

;;
;; Example bindings:
;;
;; (map! :map jai-ts-mode-map
;;       "C-M-a" #'jai-ts-mode--prev-defun
;;       "C-M-e" #'jai-ts-mode--next-defun
;;       "C-M-l" #'align-regexp
;;       "C-M-S-l" #'jai-ts-mode--align-struct)


(provide 'jai-ts-mode)

;;; jai-ts-mode.el ends here
