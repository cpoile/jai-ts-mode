;;; jai-ts-mode-scope.el --- Lexical scope in Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'treesit)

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

(defun jai-ts-mode--procedure (node)
  "Return the nearest enclosing procedure boundary for NODE."
  (treesit-parent-until node (rx bos (or "procedure_declaration" "procedure_literal") eos)))

(defun jai-ts-mode--runtime-owner (node)
  (treesit-parent-until node (rx bos (or "procedure_declaration" "procedure_literal"
                                         "struct_declaration" "enum_declaration"
                                         "struct_type" "enum_type") eos)))

(defun jai-ts-mode--binding-root (node)
  "Return the outermost procedure around NODE, including nested helpers."
  (let ((root (jai-ts-mode--procedure node)) parent)
    (while (and root (setq parent (jai-ts-mode--procedure root)))
      (setq root parent))
    root))

(defun jai-ts-mode--binding (id)
  "Return (NAME ID START END OWNER) for a lexical declaration.
An absent OWNER means the name is also visible to nested procedures."
  (when (jai-ts-mode-declaration-name-p id)
    (let* ((decl (treesit-node-parent id))
           (parent (treesit-node-parent decl))
           (kind (treesit-node-type decl))
           (name (treesit-node-text id t))
           (owner (jai-ts-mode--procedure decl))
           scope start)
      (pcase kind
        ((or "variable_declaration" "const_declaration" "procedure_declaration"
             "struct_declaration" "enum_declaration")
         (when (and owner (equal (treesit-node-type parent) "block")
                    (not (member (treesit-node-type (treesit-node-parent parent))
                                 '("struct_declaration" "enum_declaration"
                                   "struct_type" "enum_type"))))
           (setq scope parent)
           ;; A variable initializer can refer to the outer binding.
           (if (equal kind "variable_declaration")
               (setq start (treesit-node-end decl))
             (setq owner nil))))
        ("iterator_binding"
         (setq scope (treesit-node-child-by-field-name parent "body")))
        ((or "parameter" "named_return" "polymorphic_type")
         (when-let* ((signature (treesit-parent-until decl (rx bos "procedure" eos)))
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
(defvar jai-ts-mode--declarations-query
  (treesit-query-compile
   'jai '((procedure_declaration name: (identifier) @id)
          (struct_declaration name: (identifier) @id)
          (enum_declaration name: (identifier) @id)
          (const_declaration name: (identifier) @id)
          (variable_declaration name: (identifier) @id)
          (parameter name: (identifier) @id)
          (named_return name: (identifier) @id)
          (iterator_binding (identifier) @id)
          (polymorphic_type (identifier) @id))))
(defvar jai-ts-mode--loops-query
  (treesit-query-compile 'jai '((for_statement) @loop)))

(defun jai-ts-mode--bindings (root &optional name)
  "Collect lexical bindings in ROOT, optionally restricted to NAME.
Inner scopes take precedence.  Implicit iterators mask outer variables."
  (let (bindings)
    (dolist (id (treesit-query-capture
                 root jai-ts-mode--declarations-query nil nil t))
      (when-let* (((or (not name) (equal name (treesit-node-text id t))))
                  (binding (jai-ts-mode--binding id)))
        (push binding bindings)))
    (when (member name '(nil "it" "it_index"))
      (dolist (loop (treesit-query-capture root jai-ts-mode--loops-query nil nil t))
        (when-let* ((body (treesit-node-child-by-field-name loop "body")))
          (let* ((iterator (treesit-node-child-by-field-name loop "iterator"))
                 (binding (seq-find (lambda (n) (equal (treesit-node-type n) "iterator_binding"))
                                    (treesit-node-children loop t)))
                 (count (if binding (length (treesit-query-capture binding jai-ts-mode--identifiers-query)) 0)))
            (dolist (implicit (append (when (zerop count) '("it"))
                                      (when (and (< count 2)
                                                 (not (equal (treesit-node-type iterator) "range_expression")))
                                        '("it_index"))))
              (push (list implicit nil (treesit-node-start body) (treesit-node-end body)
                          (jai-ts-mode--procedure loop)) bindings))))))
    (cl-stable-sort bindings #'> :key (lambda (b) (nth 2 b)))))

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
    (when-let* ((err (treesit-parent-until node "\\`ERROR\\'" t)))
      (let (locals)
        (dolist (child (treesit-node-children err t))
          (when (<= (treesit-node-end child) pos)
            (pcase (treesit-node-type child)
              ("procedure"
               (setq locals nil)
               (dolist (param (treesit-query-capture child '((parameter name: (identifier) @id)) nil nil t))
                 (when (treesit-node-eq child (treesit-parent-until param "\\`procedure\\'"))
                   (push (cons (treesit-node-text param t) param) locals))))
              ((or "variable_declaration" "const_declaration")
               (when-let* ((id (treesit-node-child-by-field-name child "name")))
                 (push (cons (treesit-node-text id t) id) locals))))))
        locals))))

(defun jai-ts-mode-local-occurrences (node)
  "Return (DECLARATION . USES) for a lexical name at NODE, or nil."
  (when-let* (((equal (treesit-node-type node) "identifier"))
              (root (jai-ts-mode--binding-root node))
              (name (treesit-node-text node t))
              (bindings (jai-ts-mode--bindings root name)))
    (let ((groups (make-hash-table :test #'eql)) target)
      (dolist (id (treesit-query-capture
                   root `(((identifier) @id (:equal @id ,name))) nil nil t))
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
