;;; jai-ts-mode-scope.el --- Lexical scope in Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'treesit)

(defun jai-ts-mode--parser (&optional buffer)
  "Return the first Jai parser in BUFFER or the current buffer, if any."
  ;; Emacs 29 has no language argument for `treesit-parser-list'.
  (seq-find (lambda (parser) (eq (treesit-parser-language parser) 'jai))
            (treesit-parser-list buffer)))

(defun jai-ts-mode--ancestor (node type &optional include-node)
  "Find NODE's nearest ancestor of TYPE, starting at NODE if INCLUDE-NODE."
  ;; Emacs 29 only accepts a function predicate here.
  (treesit-parent-until node (lambda (n) (equal (treesit-node-type n) type))
                        include-node))

(defun jai-ts-mode--node-at-point ()
  "Return the leaf at point, accepting point just after an identifier."
  (let* ((bounds (bounds-of-thing-at-point 'symbol))
         (pos (if (and bounds (= (cdr bounds) (point))) (1- (point)) (point)))
         (node (treesit-node-at pos 'jai)))
    ;; On whitespace `treesit-node-at' can return a neighboring token.
    (and node (<= (treesit-node-start node) pos) (< pos (treesit-node-end node)) node)))

(defun jai-ts-mode--field-statement (decl)
  "Return the outer declaration statement for a field DECL."
  (let ((p (treesit-node-parent decl)))
    (when (equal (treesit-node-type p) "using_statement")
      (setq decl p p (treesit-node-parent p)))
    (if (equal (treesit-node-type p) "overlay_statement") p decl)))

(defun jai-ts-mode--overlay-anchor-p (node)
  "Whether NODE names the storage field in a simple #overlay (field)."
  (and (equal (treesit-node-type node) "identifier")
       (equal (treesit-node-type (treesit-node-parent node)) "overlay_statement")))

(defun jai-ts-mode--member-owner (decl)
  "Return the aggregate owning DECL, crossing field wrappers and static branches."
  (let ((p (treesit-node-parent (jai-ts-mode--field-statement decl))))
    (when (equal (treesit-node-type p) "block")
      (setq p (treesit-node-parent p)))
    (while (member (treesit-node-type p)
                   '("static_if_statement" "static_if_case_statement" "switch_case"))
      (setq p (treesit-node-parent p))
      (when (equal (treesit-node-type p) "block")
        (setq p (treesit-node-parent p))))
    (when (member (treesit-node-type p)
                  '("struct_declaration" "struct_type" "enum_declaration" "enum_type"))
      p)))

(defconst jai-ts-mode--identifier-gap
  (rx "\\" (* (any " \t\n\r\v\f")))
  "Alignment inside a Jai identifier, as accepted by the grammar.")

(defun jai-ts-mode--identifier (node)
  "Return NODE's lookup name, preserving the original spelling in source."
  (let ((text (treesit-node-text node t)))
    (if (and text (string-search "\\" text))
        (replace-regexp-in-string jai-ts-mode--identifier-gap "" text t t)
      text)))

(defun jai-ts-mode--identifier-pattern (name)
  "Find candidate spellings of NAME. Check the parsed identifier for equality."
  (let ((gap (concat "\\(?:" jai-ts-mode--identifier-gap "\\)?")))
    ;; Repeating the optional gap thousands of times exceeds Emacs's
    ;; compiled regexp limit. Use a bounded pattern for generated names.
    (if (length> name 256)
        (concat (regexp-quote (substring name 0 1))
                "\\(?:" gap (rx (or (any "a-zA-Z0-9_") (not ascii))) "\\)*")
      (mapconcat (lambda (c) (regexp-quote (char-to-string c))) name gap))))

(defun jai-ts-mode--source-line (end)
  "Show the source line at point, including a continued identifier up to END.
Flatten newlines one-for-one so xref can highlight the original span."
  (let ((start (line-beginning-position)) (eol (line-end-position)))
    (if (<= end eol) (buffer-substring-no-properties start eol)
      (save-excursion
        (goto-char end)
        (subst-char-in-string ?\n ?\s (buffer-substring-no-properties start (line-end-position)))))))

(defun jai-ts-mode--identifiers-named (root name)
  "Collect identifier nodes in ROOT whose lookup name is NAME."
  ;; Emacs 29.1 needs the capture names to evaluate query predicates.
  (if (save-excursion
        (goto-char (treesit-node-start root))
        (search-forward "\\" (treesit-node-end root) t))
      (let ((case-fold-search nil)
            (pattern (concat "\\`" (jai-ts-mode--identifier-pattern name) "\\'")))
        (seq-filter (lambda (id) (equal name (jai-ts-mode--identifier id)))
                    (mapcar #'cdr (treesit-query-capture
                                   root `(((identifier) @id (:match ,pattern @id)))))))
    (mapcar #'cdr (treesit-query-capture root `(((identifier) @id (:equal @id ,name)))))))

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
        ("mixed_assignment"
         ;; In a:, b = pair() only a introduces a local.
         (let ((next (treesit-node-next-sibling node)))
           (while (and next (treesit-node-check next 'extra))
             (setq next (treesit-node-next-sibling next)))
           (member (treesit-node-type next) '(":," ":"))))
        ("expression_statement"
         ;; Bare enum members parse as statements in the enum's block.
         (member (treesit-node-type (jai-ts-mode--member-owner parent))
                 '("enum_declaration" "enum_type")))))))

(defun jai-ts-mode--procedure (node)
  "Return the nearest enclosing procedure or #run block for NODE."
  (let ((p (and node (treesit-node-parent node))))
    (while (and p (let ((k (treesit-node-type p)))
                    (not (or (equal k "procedure_declaration")
                             (equal k "procedure_literal")
                             (equal k "run_block")))))
      (setq p (treesit-node-parent p)))
    p))

(defun jai-ts-mode--runtime-owner (node)
  (let ((p (and node (treesit-node-parent node))))
    (while (and p (not (member (treesit-node-type p)
                               '("procedure_declaration" "procedure_literal" "run_block"
                                 "struct_declaration" "enum_declaration"
                                 "struct_type" "enum_type"))))
      (setq p (treesit-node-parent p)))
    p))

(defun jai-ts-mode--binding-root (node)
  "Return the outermost procedure around NODE, including nested helpers."
  (let ((root (jai-ts-mode--procedure node)) parent)
    (while (and root (setq parent (jai-ts-mode--procedure root)))
      (setq root parent))
    root))

(defun jai-ts-mode--block-start (node)
  "Return the beginning of NODE's lexical body, excluding case labels."
  (pcase (treesit-node-type node)
    ("block" (treesit-node-start node))
    ("switch_case"
     (let ((part (treesit-node-child node 0)))
       (while (and part (not (equal (treesit-node-type part) ";")))
         (setq part (treesit-node-next-sibling part)))
       (and part (treesit-node-end part))))))

(defun jai-ts-mode--binding (id &optional trusted root)
  "Return (NAME ID START END OWNER) for a lexical declaration.
An absent OWNER means the name is also visible to nested procedures.
When TRUSTED is non-nil, ID is already known to be a declaration name.
When ROOT is non-nil, use it to avoid parent walks on direct body locals."
  (when (or trusted (jai-ts-mode-declaration-name-p id))
    (let* ((decl (treesit-node-parent id))
           (parent (treesit-node-parent decl))
           (kind (treesit-node-type decl))
           (name (jai-ts-mode--identifier id))
           (owner (if (and root parent
                           (equal (treesit-node-type parent) "block")
                           (treesit-node-eq (treesit-node-parent parent) root))
                      root
                    (jai-ts-mode--procedure decl)))
           scope start)
      (when (equal (treesit-node-type parent) "using_statement")
        (setq parent (treesit-node-parent parent)))
      (pcase kind
        ((or "variable_declaration" "mixed_assignment")
         ;; An inline #if adds the variable to the surrounding block.
         ;; Keep the outer binding in the initializer and any else arm.
         (setq start (treesit-node-end decl))
         (while (equal (treesit-node-type parent) "static_if_statement")
           (setq start (treesit-node-end parent)
                 parent (treesit-node-parent parent)))
         (when (and owner (jai-ts-mode--block-start parent)
                    (if (equal kind "mixed_assignment")
                        (jai-ts-mode-declaration-name-p id)
                      (not (jai-ts-mode--member-owner decl))))
           (setq scope parent)))
        ((or "const_declaration" "procedure_declaration" "struct_declaration" "enum_declaration")
         (when (and owner (setq start (jai-ts-mode--block-start parent))
                    (not (jai-ts-mode--member-owner decl)))
           (setq scope parent owner nil)))
        ("iterator_binding"
         (setq scope (treesit-node-child-by-field-name parent "body")))
        ((and "parameter"
              (guard (equal (treesit-node-type (treesit-node-parent parent)) "struct_declaration")))
         ;; A procedure-local struct can shadow an enclosing $T.
         (setq scope (treesit-node-parent parent) owner nil))
        ((or "parameter" "named_return" "polymorphic_type")
         (when-let* ((signature (jai-ts-mode--ancestor decl "procedure"))
                     ((treesit-node-eq (treesit-node-parent signature) owner)))
           (setq scope owner start (treesit-node-end decl))
           (when (or (equal kind "polymorphic_type")
                     (member (treesit-node-type (treesit-node-prev-sibling id)) '("$" "$$")))
             (setq owner nil)))))
      (when scope
        (list name id (or start (treesit-node-start scope)) (treesit-node-end scope) owner)))))

(defvar jai-ts-mode--identifiers-query
  (treesit-query-compile 'jai '((identifier) @id)))
;; Match declaration sites in the parser.  Walking every reference in Lisp
;; dominates completion and signature lookup in long procedures.
(defvar jai-ts-mode--bindings-query
  (treesit-query-compile
   'jai '((procedure_declaration name: (identifier) @id)
          (struct_declaration name: (identifier) @id)
          (enum_declaration name: (identifier) @id)
          (const_declaration name: (identifier) @id)
          (variable_declaration name: (identifier) @id)
          (mixed_assignment (identifier) @id)
          (parameter name: (identifier) @id)
          (named_return name: (identifier) @id)
          (iterator_binding (identifier) @id)
          (polymorphic_type (identifier) @id)
          (for_statement) @loop)))

(defvar-local jai-ts-mode--bindings-cache nil
  "Cached (TICK ROOT . BINDINGS) for the last queried outermost procedure.")

(defun jai-ts-mode--bindings-compute (root &optional name)
  "Compute lexical bindings in ROOT, optionally restricted to NAME."
  (let (bindings loops)
    ;; Keep implicit bindings after explicit ones without scanning ROOT twice.
    (dolist (capture (treesit-query-capture root jai-ts-mode--bindings-query))
      (if (eq (car capture) 'loop)
          (push (cdr capture) loops)
        (when-let* ((id (cdr capture))
                    ((or (not name) (equal name (jai-ts-mode--identifier id))))
                    (binding (jai-ts-mode--binding id t root)))
          (push binding bindings))))
    (when (member name '(nil "it" "it_index"))
      (dolist (loop (nreverse loops))
        (when-let* ((body (treesit-node-child-by-field-name loop "body")))
          (let* ((iterator (treesit-node-child-by-field-name loop "iterator"))
                 (binding (let ((count (treesit-node-child-count loop t))
                                (i 0) found)
                            (while (and (< i count) (not found))
                              (let ((child (treesit-node-child loop i t)))
                                (if (equal (treesit-node-type child) "iterator_binding")
                                    (setq found child)
                                  (setq i (1+ i)))))
                            found))
                 (count (if binding (length (treesit-query-capture binding jai-ts-mode--identifiers-query)) 0)))
            (dolist (implicit (append (when (zerop count) '("it"))
                                      (when (and (< count 2)
                                                 (not (equal (treesit-node-type iterator) "range_expression")))
                                        '("it_index"))))
              (push (list implicit nil (treesit-node-start body) (treesit-node-end body)
                          (jai-ts-mode--procedure loop)) bindings))))))
    (cl-stable-sort bindings #'> :key (lambda (b) (nth 2 b)))))

(defun jai-ts-mode--bindings (root &optional name)
  "Collect lexical bindings in ROOT, optionally restricted to NAME.
Inner scopes take precedence.  Implicit iterators mask outer variables."
  (let* ((tick (buffer-chars-modified-tick))
         (hit (and jai-ts-mode--bindings-cache
                   (equal tick (car jai-ts-mode--bindings-cache))
                   (let ((cached-root (cadr jai-ts-mode--bindings-cache)))
                     (and (not (treesit-node-check cached-root 'outdated))
                          (treesit-node-eq cached-root root))))))
    (cond
     (hit
      (let ((bindings (cddr jai-ts-mode--bindings-cache)))
        (if (not name) bindings
          (cl-loop for b in bindings when (equal name (car b)) collect b))))
     ((not name)
      (let ((bindings (jai-ts-mode--bindings-compute root nil)))
        (setq jai-ts-mode--bindings-cache (cons tick (cons root bindings)))
        bindings))
     (t
      (when (and jai-ts-mode--bindings-cache
                 (not (equal tick (car jai-ts-mode--bindings-cache))))
        (setq jai-ts-mode--bindings-cache nil))
      (jai-ts-mode--bindings-compute root name)))))

(defun jai-ts-mode--visible-binding-p (binding pos owner)
  (and (<= (nth 2 binding) pos) (< pos (nth 3 binding))
       (or (not (nth 4 binding)) (treesit-node-eq (nth 4 binding) owner))))

(defun jai-ts-mode-visible-locals (node pos)
  "Return an alist of names and declaration nodes visible at POS near NODE."
  (if-let* ((root (jai-ts-mode--binding-root node)))
      (let ((owner (jai-ts-mode--runtime-owner node)) (seen (make-hash-table :test #'equal)) result)
        (dolist (binding (jai-ts-mode--bindings root))
          (when (and (jai-ts-mode--visible-binding-p binding pos owner)
                     (not (gethash (car binding) seen)))
            (puthash (car binding) t seen)
            (push (cons (car binding) (cadr binding)) result)))
        result)
    ;; A missing closing brace can flatten the entire body into ERROR.
    (when-let* ((err (jai-ts-mode--ancestor node "ERROR" t)))
      (let (locals)
        (dolist (child (treesit-node-children err t))
          (when (<= (treesit-node-end child) pos)
            (pcase (treesit-node-type child)
              ("procedure"
               (setq locals nil)
               (dolist (param (treesit-query-capture child '((parameter name: (identifier) @id)) nil nil t))
                 (when (treesit-node-eq child (jai-ts-mode--ancestor param "procedure"))
                   (push (cons (jai-ts-mode--identifier param) param) locals))))
              ((or "variable_declaration" "const_declaration")
               (when-let* ((id (treesit-node-child-by-field-name child "name")))
                 (push (cons (jai-ts-mode--identifier id) id) locals))))))
        locals))))

(defun jai-ts-mode-local-occurrences (node)
  "Return (DECLARATION . USES) for a lexical name at NODE, or nil."
  (when-let* (((equal (treesit-node-type node) "identifier"))
              (root (jai-ts-mode--binding-root node))
              (name (jai-ts-mode--identifier node))
              (bindings (jai-ts-mode--bindings root name)))
    (let ((groups (make-hash-table :test #'eql)) target)
      (dolist (id (jai-ts-mode--identifiers-named root name))
        (let* ((pos (treesit-node-start id))
               (owner (jai-ts-mode--runtime-owner id))
               (declaration (jai-ts-mode-declaration-name-p id))
               (binding
                (seq-find
                 (lambda (b)
                   (and (equal name (car b))
                        (if declaration
                            (and (cadr b) (treesit-node-eq id (cadr b)))
                          (jai-ts-mode--visible-binding-p b pos owner))))
                 bindings)))
          (when (and (cadr binding)
                     (not (equal (treesit-node-field-name id) "member"))
                     (not (jai-ts-mode--overlay-anchor-p id))
                     (not (and (equal (treesit-node-type (treesit-node-parent id))
                                      "field_initializer")
                               (equal (treesit-node-field-name id) "name"))))
            (let ((key (treesit-node-start (cadr binding))))
              (unless declaration (push id (gethash key groups)))
              (when (treesit-node-eq id node) (setq target (cadr binding)))))))
      (when target
        (cons target (nreverse (gethash (treesit-node-start target) groups)))))))

(provide 'jai-ts-mode-scope)
;;; jai-ts-mode-scope.el ends here
