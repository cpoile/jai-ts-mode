;;; jai-ts-mode-targets.el --- Resolve Jai call and initializer targets -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:
(require 'jai-ts-mode-context)

(defun jai-ts-mode-targets-label-p (node)
  "Whether NODE names a field or parameter, independently of lexical scope."
  (and (equal (treesit-node-field-name node) "name")
       (equal (treesit-node-type (treesit-node-parent node)) "field_initializer")))

(defun jai-ts-mode-targets--parameter (entry name)
  "Locate NAME in ENTRY's signature without retaining syntax nodes."
  (when-let* ((param (assoc name (jai-ts-mode-entry-parameters entry)))
              (offset (nth 4 param)))
    (let ((pos (+ (jai-ts-mode-index-position entry) offset)))
      (if (jai-ts-mode-entry-version entry)
          (jai-ts-mode-entry-create :name name :kind "parameter" :scope 'local
                                    :file (jai-ts-mode-entry-file entry)
                                    :version (jai-ts-mode-entry-version entry)
                                    :pos pos :line :unknown)
        (let ((id (treesit-node-at pos 'jai)))
          (jai-ts-mode-index--entry (treesit-node-parent id) id buffer-file-name 'local))))))

(defun jai-ts-mode-targets--struct (app locals)
  "Resolve the qualified struct name of parameterized type APP."
  (let* ((head (treesit-node-child app 0 t))
         (id (if (equal (treesit-node-type head) "member_type")
                 (treesit-node-child-by-field-name head "member")
               head))
         (name (jai-ts-mode--identifier id))
         (entries (if (eq id head)
                      (jai-ts-mode-types--lookup name nil locals id)
                    (jai-ts-mode-types-lookup name id))))
    (when (and (length= entries 1)
               (equal (jai-ts-mode-entry-kind (car entries)) "struct_declaration"))
      entries)))

(defun jai-ts-mode-targets-call (call locals &optional partial shared)
  "Resolve CALL against LOCALS, returning hydrated candidates.
PARTIAL retains signatures with required arguments still to enter.
SHARED is an optional lookup table from a reference search."
  (let* ((fn (treesit-node-child-by-field-name call "function"))
         (entries
          (pcase (treesit-node-type fn)
            ("identifier"
             (car (jai-ts-mode-types--select (jai-ts-mode--identifier fn) fn locals shared)))
            ("member_expression"
             (when-let* ((id (treesit-node-child-by-field-name fn "member")))
               (jai-ts-mode-types-lookup (jai-ts-mode--identifier id) id)))
            ((guard (equal (treesit-node-type call) "parameterized_type"))
             (jai-ts-mode-targets--struct call locals)))))
    (jai-ts-mode-call-filter entries call locals (not partial))))

(defun jai-ts-mode-targets--label (name node)
  "Resolve a label against its direct owner, never an unrelated global."
  (let* ((owner (treesit-node-parent (treesit-node-parent node)))
         (locals (jai-ts-mode-visible-locals node (treesit-node-start node))))
    (pcase (treesit-node-type owner)
      ("struct_literal"
       (seq-filter (lambda (e) (and (equal name (jai-ts-mode-entry-name e))
                                    (equal (jai-ts-mode-entry-kind e) "variable_declaration")
                                    (not (eq (jai-ts-mode-entry-scope e) 'enum-member))))
                   (car (if (treesit-node-child-by-field-name owner "type")
                            (jai-ts-mode-types--expression owner locals 0 0)
                          (jai-ts-mode-context-expected owner locals)))))
      ("assignment_parameters"
       (let ((call (treesit-node-parent owner)))
         (if (equal (treesit-node-type call) "import")
             (jai-ts-mode-index-import-parameters call owner name)
           (cl-loop for e in (jai-ts-mode-targets-call call locals)
                    for param = (jai-ts-mode-targets--parameter e name)
                    when param collect param)))))))

(defun jai-ts-mode-targets-binding (name node)
  "Find the lexical binding of NAME at NODE unless syntax selects a member."
  (and (not (equal (treesit-node-field-name node) "member"))
       (not (jai-ts-mode-targets-label-p node))
       (not (jai-ts-mode--overlay-anchor-p node))
       (assoc name (jai-ts-mode-visible-locals node (treesit-node-start node)))))

(defun jai-ts-mode-targets-local-procedures (name node binding)
  "Find the overloads selected at NODE for local procedure BINDING."
  (if (jai-ts-mode-declaration-name-p node)
      (list (jai-ts-mode-index--entry (treesit-node-parent node) node buffer-file-name 'local))
    (let ((scope (treesit-node-parent (treesit-node-parent binding))))
      (jai-ts-mode-call-filter
       (jai-ts-mode-local-overloads scope name)
       (and (equal (treesit-node-field-name node) "function") (treesit-node-parent node))
       (jai-ts-mode-visible-locals node (treesit-node-start node)) t))))

(defun jai-ts-mode-targets-member-declaration-p (node)
  "Whether NODE declares an aggregate member, including a promoted field."
  (and node (jai-ts-mode-declaration-name-p node)
       (jai-ts-mode--member-owner (treesit-node-parent node))))

(defun jai-ts-mode-targets (name node &optional shared)
  "Return source declarations of NAME at NODE for jumps and references.
SHARED is a common table for unqualified names in a reference search."
  (cond
   ((and node (jai-ts-mode-targets-label-p node)) (jai-ts-mode-targets--label name node))
   ((and node (jai-ts-mode-context-literal-p node)) (jai-ts-mode-context-targets name node))
   ((and node (equal (treesit-node-field-name node) "name")
         (equal (treesit-node-type (treesit-node-parent node)) "parameter"))
    (list (jai-ts-mode-index--entry (treesit-node-parent node) node buffer-file-name 'local)))
   (t
    (let* ((member (and node (equal (treesit-node-field-name node) "member")))
           (fn (if member (treesit-node-parent node) node)))
      (if (and fn (equal (treesit-node-field-name fn) "function")
               (equal (treesit-node-type (treesit-node-parent fn)) "call_expression"))
          (jai-ts-mode-targets-call (treesit-node-parent fn)
                                    (jai-ts-mode-visible-locals node (treesit-node-start node))
                                    nil shared)
        (jai-ts-mode-types-lookup name node shared))))))

(provide 'jai-ts-mode-targets)
;;; jai-ts-mode-targets.el ends here
