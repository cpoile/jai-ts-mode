;;; jai-ts-mode.el --- Tree-sitter major mode for Jai -*- lexical-binding: t -*-

;; Author: Christopher Poile
;; URL: https://github.com/cpoile/jai-ts-mode
;; Keywords: jai languages tree-sitter
;; Version: 0.2.0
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

;; Highlight, indent and navigate Jai using the grammar at
;; https://github.com/cpoile/tree-sitter-jai.  Optional source tools
;; provide xref, completion, documentation and Eldoc without a server.
;; Set `jai-ts-mode-enable-tools' to nil to disable them.

;; Much of the structure of this code is based on valignatev's jai-mode (thank you!)
;; https://github.com/valignatev/jai-mode/blob/master/jai-mode.el
;; And the odin-ts-mode by Sampie159 (thank you!)
;; https://github.com/Sampie159/odin-ts-mode

;;; Code:

(require 'seq)
(require 'treesit)

(defgroup jai-ts nil
  "Major mode for editing jai files."
  :prefix "jai-ts-"
  :group 'languages)

(defvar jai-ts-mode-enable-tools)
(declare-function jai-ts-mode-tools-mode "jai-ts-mode-tools" (&optional arg))
;; Also support loading the checkout directly with `load-file'.
(let ((load-path (if load-file-name
                     (cons (file-name-directory load-file-name) load-path)
                   load-path)))
  (require 'jai-ts-mode-tools))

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

(defun jai-ts-mode--static-if-value (node)
  "Return the integer value of a literal condition NODE, or nil if unknown.
Represent false and true as 0 and 1 so unknown is distinct from false."
  (pcase (treesit-node-type node)
    ("boolean" (if (equal (treesit-node-text node t) "true") 1 0))
    ("integer"
     (let ((digits (downcase (string-replace "_" "" (treesit-node-text node t)))))
       (cond ((string-prefix-p "0x" digits) (string-to-number (substring digits 2) 16))
             ((string-prefix-p "0b" digits) (string-to-number (substring digits 2) 2))
             ((string-prefix-p "0o" digits) (string-to-number (substring digits 2) 8))
             (t (string-to-number digits)))))
    ("parenthesized_expression"
     (when-let* ((inner (seq-find (lambda (child) (not (treesit-node-check child 'extra)))
                                  (treesit-node-children node t))))
       (jai-ts-mode--static-if-value inner)))
    ("binary_expression"
     (when-let* ((op (treesit-node-child-by-field-name node "operator"))
                 (compare (pcase (treesit-node-type op)
                            ("==" #'=) ("!=" #'/=)
                            ("<" #'<) ("<=" #'<=) (">" #'>) (">=" #'>=)))
                 (left (jai-ts-mode--static-if-value
                        (treesit-node-child-by-field-name node "left")))
                 (right (jai-ts-mode--static-if-value
                         (treesit-node-child-by-field-name node "right"))))
       (if (funcall compare left right) 1 0)))))

(defun jai-ts-mode--fontify-static-if (node override start end &rest _)
  "Highlight the inactive branch of NODE within START and END using OVERRIDE."
  (when-let* ((condition (treesit-node-child-by-field-name node "condition"))
              ((not (treesit-node-check condition 'has-error)))
              (value (jai-ts-mode--static-if-value condition))
              (branch (treesit-node-child-by-field-name
                       node (if (zerop value) "consequence" "alternative"))))
    (treesit-fontify-with-override
     (treesit-node-start branch) (treesit-node-end branch)
     'font-lock-comment-face override start end)))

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
Used on `jit-lock-after-change-extend-region-functions' so editing the
condition immediately updates its branches."
  (dolist (position (list start (max start (1- end)) (1- start)))
    (when-let* ((node (jai-ts-mode--enclosing-static-if position)))
      (setq jit-lock-start (min jit-lock-start (treesit-node-start node))
            jit-lock-end (max jit-lock-end (treesit-node-end node))))))

(defun jai-ts-mode--string-region (beg end)
  "Extend BEG and END to include complete old and new #string bodies."
  (pcase-let* ((`(,lo . ,hi) (syntax-propertize-multiline beg end))
               (first (treesit-node-at (max (point-min) (1- lo)) 'jai))
               (last (treesit-node-at (max lo (1- hi)) 'jai)))
    (cons (if (equal (treesit-node-type first) "heredoc_body")
              (min lo (treesit-node-start first)) lo)
          (if (equal (treesit-node-type last) "heredoc_body")
              (max hi (treesit-node-end last)) hi))))

(defun jai-ts-mode--string-change (beg end _old)
  "Invalidate earlier syntax when an edit at BEG changes a closing tag."
  ;; A revert may report deletion and insertion separately.  Don't ask
  ;; Tree-sitter to parse the intermediate buffer with the old text gone.
  (when (and (> beg (point-min))
             (not (if (boundp 'revert-buffer-in-progress)
                      revert-buffer-in-progress
                    (bound-and-true-p revert-buffer-in-progress-p))))
    (let ((prev (1- beg)))
      (cond
       ((get-text-property prev 'syntax-multiline)
        (syntax-ppss-flush-cache
         (or (previous-single-property-change beg 'syntax-multiline) (point-min))))
       ;; A newly completed closing tag can make previously parsed code
       ;; into literal text.  Only an indented word can be a closing tag.
       ((save-excursion
          (goto-char beg)
          (or (search-forward "\n" end t)
              (progn (skip-syntax-backward "w_" (line-beginning-position))
                     (skip-chars-backward " \t")
                     (bolp))))
        (let ((node (treesit-node-at prev 'jai)))
          (when (equal (treesit-node-type node) "heredoc_body")
            (syntax-ppss-flush-cache (treesit-node-start node)))))))))

(defvar jai-ts-mode--string-query nil
  "Compiled on first use so loading the mode requires no installed grammar.")

(defun jai-ts-mode--syntax-propertize (beg end)
  "Fence delimited strings between BEG and END for Emacs syntax commands."
  (unless jai-ts-mode--string-query
    (setq jai-ts-mode--string-query (treesit-query-compile 'jai '((heredoc_body) @body))))
  (dolist (body (treesit-query-capture (treesit-buffer-root-node 'jai)
                                      jai-ts-mode--string-query beg end t))
    (let ((start (treesit-node-start body)) (stop (treesit-node-end body)))
      (when (< start stop)
        ;; After a terminator repair the previous parse may have cached a
        ;; comment opener inside the body.  Resume before the new fence.
        (save-excursion (syntax-ppss start))
        (put-text-property start stop 'syntax-multiline t)
        (put-text-property start (1+ start) 'syntax-table (string-to-syntax "|"))
        (put-text-property (1- stop) stop 'syntax-table (string-to-syntax "|"))))))

(defvar jai-ts-mode--indent-rules
  `((jai
     ;;((parent-is "source_file") column-0 0)
     ((node-is ")") parent-bol 0)
     ((node-is "]") parent-bol 0)
     ((node-is "}") parent-bol 0)
     ((node-is "else_clause") parent-bol 0)
     ((parent-is "heredoc_body") no-indent 0)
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
  '((comment (static_if_statement) @jai-ts-mode--fontify-static-if)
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
     ;; Explicit members are already covered by const_declaration.
     (enum_declaration (block (expression_statement (identifier) @font-lock-type-face)))
     (enum_type (block (expression_statement (identifier) @font-lock-type-face)))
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
     (enum_declaration (block (identifier) @font-lock-type-face))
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
    (type (enum_field :anchor (identifier) @font-lock-type-face))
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
              (progn
                ;; Validate eagerly, but give font-lock the source query.
                ;; Emacs 29 and 30 mishandle precompiled queries here.
                (treesit-query-compile 'jai (cdr spec) t)
                (setq rules
                      (append rules
                              (treesit-font-lock-rules
                               :language 'jai :feature (car spec) (cdr spec)))))
            (treesit-query-error
             ;; Some intermediate legacy parsers lack individual modifiers.
             (when strict (signal (car err) (cdr err))))))
        (setq jai-ts-mode--cached-rules (append rules jai-ts-mode--font-lock-rules)))))

(defun jai-ts-mode--sexp-p (node)
  "Whether NODE is a Jai expression for structural movement."
  ;; The (and named ...) predicate syntax was added in Emacs 31.
  (and (treesit-node-check node 'named)
       (not (member (treesit-node-type node)
                    '("comment" "block_comment" "block" "asm_body")))))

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

(defun jai-ts-mode--reparse-after-revert ()
  "Reparse the reverted Jai buffer without reusing the previous syntax tree."
  (save-restriction
    (widen)
    (let* ((parser (treesit-parser-create 'jai))
           (ranges (treesit-parser-included-ranges parser)))
      ;; Auto-revert can leave old subtrees at the wrong offsets.  Parse
      ;; an empty range first, as treesit.el does for a forced full parse.
      ;; Keep the parser itself so font-lock and its notifiers stay attached.
      (unwind-protect
          (progn
            (treesit-parser-set-included-ranges parser (list (cons (point-min) (point-min))))
            (treesit-parser-root-node parser))
        (treesit-parser-set-included-ranges parser ranges))
      (treesit-parser-root-node parser)
      (syntax-ppss-flush-cache (point-min)))))

;;;###autoload
(define-derived-mode jai-ts-mode prog-mode "jai"
  "Major mode for editing jai files, powered by tree-sitter."
  :group 'jai
  :syntax-table jai-ts-mode--syntax-table

  (setq-local font-lock-defaults nil)
  (when (treesit-ready-p 'jai)
    (treesit-parser-create 'jai)
    (add-hook 'after-revert-hook #'jai-ts-mode--reparse-after-revert nil t)

    (setq-local syntax-propertize-function #'jai-ts-mode--syntax-propertize)
    (add-hook 'after-change-functions #'jai-ts-mode--string-change nil t)
    (add-hook 'syntax-propertize-extend-region-functions
              #'jai-ts-mode--string-region nil t)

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
                       (sexp jai-ts-mode--sexp-p)
                       ;; Emacs 30 interprets `list' as the Lisp function
                       ;; before looking up the thing of that name.
                       (list jai-list)
                       (jai-list ,(rx bos (or "block"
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
    ;; Emacs 30's tree-sitter movement can jump past a closing
    ;; delimiter to an enclosing declaration.  Use syntax pairs as in 29.
    (when (= emacs-major-version 30)
      (setq-local forward-sexp-function nil))
    (when jai-ts-mode-enable-tools (jai-ts-mode-tools-mode 1))
    (add-hook 'jit-lock-after-change-extend-region-functions
              #'jai-ts-mode--extend-font-lock-region-for-static-if nil t)))

;;;###autoload
(when (and (require 'treesit nil t) (treesit-ready-p 'jai t))
  (add-to-list 'auto-mode-alist '("\\.jai\\'" . jai-ts-mode)))

;; to reset to nothing:
;;(unload-feature 'jai-ts-mode t)

(defconst jai-ts-mode-error-regexp
  "^\\([^ \n:]+.*\.jai\\):\\([0-9]+\\),\\([0-9]+\\):")
(defvar compilation-error-regexp-alist-alist)
(defvar compilation-error-regexp-alist)
(with-eval-after-load 'compile
  (add-to-list 'compilation-error-regexp-alist-alist
               `(jai ,jai-ts-mode-error-regexp 1 2 3 2))
  (add-to-list 'compilation-error-regexp-alist 'jai))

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

(defun jai-ts-mode-previous-definition (&optional arg)
  "Move back ARG definition names, or forward if ARG is negative.
Count procedures, structs and enums.  Land on the name even when
the declaration is indented or follows an inline #if directive."
  (interactive "p")
  ;; Keep the node start instead of backing up over indentation.
  (let ((treesit-defun-skipper #'ignore)
        (count (or arg 1)))
    ;; From an inline #if prefix, the first match is still on this line.
    (when (and (< count 0)
               (let ((end (line-end-position)))
                 (save-excursion
                   (and (beginning-of-defun-raw -1) (<= (point) end)))))
      (setq count (1- count)))
    (beginning-of-defun-raw count)))

(defun jai-ts-mode-next-definition (&optional arg)
  "Move forward ARG definition names, or backward if ARG is negative.
Starting on an inline #if prefix skips the declaration on that line."
  (interactive "p")
  (jai-ts-mode-previous-definition (- (or arg 1))))

;;
;; Example bindings:
;;
;; (map! :map jai-ts-mode-map
;;       "C-M-a" #'jai-ts-mode-previous-definition
;;       "C-M-e" #'jai-ts-mode-next-definition
;;       "C-M-l" #'align-regexp
;;       "C-M-S-l" #'jai-ts-mode--align-struct)


(provide 'jai-ts-mode)

;;; jai-ts-mode.el ends here
