;;; jai-ts-mode-types.el --- Resolve concrete Jai members -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-call)

(defun jai-ts-mode-types--member-nodes (block)
  "Collect possible members of BLOCK in source order without evaluating #if.
Never enter methods, named aggregates or expressions in conditions."
  (let ((pending (treesit-node-children block t)) result)
    (while pending
      (let ((node (pop pending)))
        (pcase (treesit-node-type node)
          ("static_if_statement"
           (dolist (field '("alternative" "consequence"))
             (when-let* ((branch (treesit-node-child-by-field-name node field)))
               (if (equal (treesit-node-type branch) "block")
                   (setq pending (nconc (treesit-node-children branch t) pending))
                 (push branch pending)))))
          ("static_if_case_statement"
           (setq pending (nconc (seq-filter (lambda (n) (equal (treesit-node-type n) "switch_case"))
                                            (treesit-node-children node t)) pending)))
          ("switch_case" (setq pending (nconc (treesit-node-children node t) pending)))
          ;; A bare struct or union contributes its fields directly.  A
          ;; named declaration or an annotation stays behind its own name.
          ("struct_type"
           (setq pending (nconc (treesit-node-children (jai-ts-mode-index-child node "block") t)
                                pending)))
          ("block"
           (when (equal (treesit-node-type (treesit-node-parent node)) "switch_case")
             (setq pending (nconc (treesit-node-children node t) pending))))
          (_ (push node result)))))
    (nreverse result)))

(defun jai-ts-mode-types--field (statement)
  "Unwrap only the declaration of an overlay, never its offset expression."
  (if (equal (treesit-node-type statement) "overlay_statement")
      (or (jai-ts-mode-index-child statement "variable_declaration")
          (jai-ts-mode-index-child statement "using_statement"))
    statement))

(defvar jai-ts-mode-types--memo nil)

(defun jai-ts-mode-types--overlay-targets (name node)
  "Find the storage field NAME in NODE's named or anonymous aggregate."
  (when-let* ((owner (jai-ts-mode--member-owner (treesit-node-parent node)))
              (block (jai-ts-mode-index-child owner "block")))
    ;; Multiple overlays often share an anchor.  Scan the owner just once
    ;; per name in a reference search, and hydrate only matching fields.
    (let* ((memo jai-ts-mode-types--memo)
           (key (and memo (list 'overlay (current-buffer) (treesit-node-start owner) name)))
           (hit (if memo (gethash key memo :absent) :absent)))
      (if (not (eq hit :absent)) hit
        (let (matches)
          (dolist (statement (jai-ts-mode-types--member-nodes block))
            (let ((field (jai-ts-mode-types--field statement)))
              (when (equal (treesit-node-type field) "using_statement")
                (setq field (jai-ts-mode-index-child field "variable_declaration")))
              (when (equal (treesit-node-type field) "variable_declaration")
                (dolist (id (treesit-node-children field t))
                  (when (and (jai-ts-mode-declaration-name-p id)
                             (equal (jai-ts-mode--identifier id) name))
                    (push (jai-ts-mode-index--entry field id buffer-file-name 'member) matches))))))
          (setq matches (nreverse matches))
          (if memo (puthash key matches memo) matches))))))

(defun jai-ts-mode-types--member-scope (field block)
  "Return FIELD's branch in BLOCK, crossing bare structs and unions."
  (let ((parent (treesit-node-parent field)))
    (while (and (not (treesit-node-eq parent block))
                (equal (treesit-node-type parent) "block")
                (equal (treesit-node-type (treesit-node-parent parent)) "struct_type"))
      (setq field (treesit-node-parent parent)
            parent (treesit-node-parent field)))
    (if (treesit-node-eq parent block) 'member
      (let ((branch (if (equal (treesit-node-type parent) "static_if_statement") field parent)))
        (list 'conditional-member (treesit-node-start branch) (treesit-node-end branch))))))

(defun jai-ts-mode-types--read-members (entry)
  "Read ENTRY's members, including struct parameters and inline types."
  (save-restriction
    (widen)
    (let* ((id (treesit-node-at (jai-ts-mode-index-position entry) 'jai))
           (decl (treesit-node-parent id))
           ;; Inline aggregates can be the direct type or a child of `types'.
           ;; Never descend into pointer, array or procedure types.
           (owner (if (member (treesit-node-type decl) '("struct_declaration" "enum_declaration"))
                      decl
                    (let ((type (treesit-node-child-by-field-name decl "type")))
                      (pcase (treesit-node-type type)
                        ((or "enum_type" "struct_type") type)
                        ("types" (or (jai-ts-mode-index-child type "enum_type")
                                     (jai-ts-mode-index-child type "struct_type")))))))
           (block (jai-ts-mode-index-child owner "block"))
           (enum (member (treesit-node-type owner) '("enum_declaration" "enum_type")))
           fields)
      (when (and block (= (treesit-node-start id) (jai-ts-mode-index-position entry))
                 (equal (jai-ts-mode--identifier id) (jai-ts-mode-entry-name entry))
                 (equal (treesit-node-type decl) (jai-ts-mode-entry-kind entry)))
        ;; Read the parameter list on the same visit as the fields, including
        ;; when a bare struct name may imply a default specialization.
        (when (eq (jai-ts-mode-entry-line entry) :unknown)
          (jai-ts-mode-index--populate-entry entry decl id))
        (dolist (field (jai-ts-mode-types--member-nodes block))
          (let* ((scope (if enum 'enum-member (jai-ts-mode-types--member-scope field block)))
                 (field (jai-ts-mode-types--field field))
                 (filter (and (equal (treesit-node-type field) "using_statement")
                              (jai-ts-mode-index-using field))))
            (when filter (setq field (or (jai-ts-mode-index-child field "variable_declaration") field)))
            (dolist (name (and field (treesit-node-children field t)))
              (when (jai-ts-mode-declaration-name-p name)
                (push (jai-ts-mode-index--entry field name (jai-ts-mode-entry-file entry)
                                                scope nil filter)
                      fields)))))
        ;; An unspecialized parameter such as table: *Table still has a
        ;; definition for table.Key_Type, even when its value is unknown.
        (when-let* ((params (jai-ts-mode-index-child owner "named_parameters")))
          (dolist (param (treesit-node-children params t))
            (when-let* (((equal (treesit-node-type param) "parameter"))
                        (name (treesit-node-child-by-field-name param "name")))
              (push (jai-ts-mode-index--entry param name (jai-ts-mode-entry-file entry) 'member)
                    fields))))
        (setf (jai-ts-mode-entry-members entry) (nreverse fields))))))

(defun jai-ts-mode-types--inline-p (entry)
  "Whether ENTRY may have a direct anonymous aggregate annotation."
  (let ((type (jai-ts-mode-entry-type entry)) (case-fold-search nil))
    (and type (string-match-p (rx bos (or "enum" "enum_flags" "struct" "union") symbol-end) type)
         (member (jai-ts-mode-entry-kind entry)
                 '("variable_declaration" "const_declaration" "parameter" "named_return")))))

(defun jai-ts-mode-types--members (entry)
  "Lazily materialize fields of a named or inline aggregate."
  (when (or (member (jai-ts-mode-entry-kind entry) '("struct_declaration" "enum_declaration"))
            (jai-ts-mode-types--inline-p entry))
    (if (eq :unknown (jai-ts-mode-entry-members entry))
        (jai-ts-mode-index--read-source
         entry (lambda () (jai-ts-mode-types--read-members entry)))
      (when (jai-ts-mode-index--entry-current-p entry)
        (jai-ts-mode-entry-members entry)))))

(defun jai-ts-mode-types-inline (entry namespace)
  "Resolve ENTRY's directly annotated aggregate in NAMESPACE."
  (when (jai-ts-mode-types--inline-p entry)
    (jai-ts-mode-types--aggregate entry namespace 0)))

(defun jai-ts-mode-local-overloads (scope name &optional aggregate)
  "Collect declarations of NAME in SCOPE, including AGGREGATE alternatives."
  (cl-loop for decl in (if aggregate (jai-ts-mode-types--member-nodes scope)
                         (treesit-node-children scope t))
           for id = (treesit-node-child-by-field-name decl "name")
           when (equal name (jai-ts-mode--identifier id))
           collect (jai-ts-mode-index--entry decl id buffer-file-name 'local)))

(defvar jai-ts-mode-types--views nil
  "Active namespace-to-view map for resolving declaring modules.")

(cl-defstruct jai-ts-mode-types--instance
  "One parameterized struct lookup.  Fields stay in their declaring module.
Arguments are interpreted in the caller's scope, including outer bindings."
  origin bindings caller locals call nested promotions node element)

(defun jai-ts-mode-types--origin (entry namespace)
  "Resolve type names relative to their declaring module."
  (if (not (jai-ts-mode-types--instance-p namespace))
      (jai-ts-mode-types--source-origin entry namespace)
    ;; A promoted field retains the lexical environment of its own type.
    (let ((scope namespace) found)
      (while (and (jai-ts-mode-types--instance-p scope)
                  (not (setq found (assq entry (jai-ts-mode-types--instance-promotions scope)))))
        (setq scope (jai-ts-mode-types--instance-origin scope)))
      (if found (cdr found) namespace))))

(defun jai-ts-mode-types--source-origin (entry namespace &optional view)
  "Locate ENTRY's source scope in NAMESPACE, preferring an explicit VIEW."
  (let* ((view (or view (and jai-ts-mode-types--views (gethash namespace jai-ts-mode-types--views))
                   (and jai-ts-mode-index-typing
                        (nth 4 (cdr (assoc namespace jai-ts-mode-index--snapshots))))))
         (root (or (jai-ts-mode-index-module-of entry view)
                   (pcase (car-safe namespace)
                     ('module (cdr namespace))
                     ('inside (nth 1 namespace))))))
    (when (or root (not (equal buffer-file-name (jai-ts-mode-entry-file entry))))
      (list 'inside root (jai-ts-mode-entry-file entry)))))

(defvar jai-ts-mode-types--overload-views nil
  "Index views shared only while comparing one set of overloads.")

(defun jai-ts-mode-types--view (namespace)
  "Share validated views across parameters, keeping block imports separate."
  (if (not jai-ts-mode-types--overload-views) (jai-ts-mode-index-view namespace)
    (or (gethash namespace jai-ts-mode-types--overload-views)
        (puthash namespace (jai-ts-mode-index-view namespace) jai-ts-mode-types--overload-views))))

(defun jai-ts-mode-types--branch-syntax-p (node arms)
  "Accept only intact ARMS or a single incomplete dot at NODE during typing."
  (or (not (treesit-node-check (treesit-buffer-root-node 'jai) 'has-error))
      (when-let* ((part (jai-ts-mode--ancestor (treesit-node-at (caar arms) 'jai)
                                                "static_if_statement")))
        (or (not (treesit-node-check part 'has-error))
            (when (and jai-ts-mode-index-typing (eq (char-before) ?.))
              ;; Follow one path to ERROR.  A missing brace or any second
              ;; error could have changed which branch owns a declaration.
              (while (and part (not (equal (treesit-node-type part) "ERROR")))
                (let ((bad (seq-filter (lambda (n) (treesit-node-check n 'has-error))
                                       (treesit-node-children part))))
                  (setq part (and (length= bad 1) (car bad)))))
              (and part (= (treesit-node-end node) (1- (point)))
                   (= (treesit-node-end part) (point))
                   (memq (treesit-node-start part) (list (1- (point)) (treesit-node-start node)))))))))

(defun jai-ts-mode-types--branch-imports (entries node)
  "Exclude same-file import aliases in arms incompatible with NODE.
An independent #if is not evidence that another alias is hidden."
  (if-let* ((node) (entries)
            ((cl-loop for e in entries
                      always (and (equal (jai-ts-mode-entry-kind e) "import")
                                  (equal (jai-ts-mode-entry-file e) buffer-file-name)
                                  (jai-ts-mode-index--entry-current-p e))))
            (arms (jai-ts-mode-index--conditional-arms node))
            ((jai-ts-mode-types--branch-syntax-p node arms)))
      (seq-remove (lambda (e) (jai-ts-mode-index--opposite-arm-p e arms)) entries)
    entries))

(defun jai-ts-mode-types--lookup (name namespace locals &optional node shared)
  "Resolve NAME without falling through a shadowing lexical binding."
  (if-let* ((binding (and (not namespace) (assoc name locals))))
      (when-let* ((id (cdr binding)))
        (let ((decl (treesit-node-parent id)))
          (pcase (treesit-node-type decl)
            ("procedure_declaration" (jai-ts-mode-local-overloads (treesit-node-parent decl) name))
            ("const_declaration"
             ;; Preserve the literal import for qualified uses of a local alias.
             (let* ((value (jai-ts-mode-index--initializer decl id))
                    (spec (and (equal (treesit-node-type value) "import")
                               (jai-ts-mode-source-directive value))))
               (list (jai-ts-mode-index--entry decl id buffer-file-name 'local spec nil value))))
            (_ (list (jai-ts-mode-index--entry decl id buffer-file-name 'local))))))
    (let* ((imports (and node (not namespace) (jai-ts-mode-index-local-imports node)))
           (view (cond ((and imports (gethash name imports)) imports)
                       (shared shared)
                       (t (jai-ts-mode-types--view namespace)))))
      (when jai-ts-mode-types--views (puthash namespace view jai-ts-mode-types--views))
      (if (and node (equal (treesit-node-field-name node) "function"))
          (jai-ts-mode-index-call-entries name view)
        (jai-ts-mode-types--branch-imports (jai-ts-mode-index-get name view)
                                           (and (not namespace) node))))))

(defvar jai-ts-mode-types--path nil)

(defvar jai-ts-mode-types--remaining nil
  "Remaining distinct expansions in one aggregate promotion graph.")

(defun jai-ts-mode-types--declared-type (entry)
  "Follow ENTRY's type only while its source version is current."
  (and (jai-ts-mode-index-hydrate entry)
       (jai-ts-mode-index--entry-current-p entry)
       (jai-ts-mode-entry-type entry)))

(defun jai-ts-mode-types--local-node (entry)
  "Return ENTRY's declaration site for resolving procedure-local imports."
  (when (or (eq (jai-ts-mode-entry-scope entry) 'local)
            ;; Fields of local aggregates, like their owner, have no
            ;; source-index version.  Never read another file's position.
            (and (or (eq (jai-ts-mode-entry-scope entry) 'member)
                     (jai-ts-mode-index-branch entry))
                 (not (jai-ts-mode-entry-version entry))
                 (equal (jai-ts-mode-entry-file entry) buffer-file-name)))
    (treesit-node-at (jai-ts-mode-entry-pos entry) 'jai)))

(defun jai-ts-mode-types--locals (entry)
  "Use bindings at ENTRY's declaration, never those of a distant caller."
  (when-let* ((node (jai-ts-mode-types--local-node entry)))
    (let* ((pos (treesit-node-start node))
           (locals (jai-ts-mode-visible-locals node pos)))
      ;; In (s: S(T), y: $T), the later polymorphic T must not resolve
      ;; to a global.  Ordinary value parameters retain lexical order.
      (when-let* (((eq (jai-ts-mode-entry-scope entry) 'local))
                  ((equal (jai-ts-mode-entry-kind entry) "parameter"))
                  (params (jai-ts-mode--ancestor node "named_parameters"))
                  (end (treesit-node-end params))
                  ((save-excursion (goto-char pos) (search-forward "$" end t)))
                  (root (jai-ts-mode--binding-root node)))
        (dolist (binding (jai-ts-mode--bindings root))
          (when (and (not (nth 4 binding)) (< pos (nth 2 binding) end))
            (push (cons (car binding) nil) locals))))
      locals)))

(defvar jai-ts-mode-types--implicit-deref t
  "Allow implicit dereferencing for member access, including through aliases.")

(defun jai-ts-mode-types--aggregate (entry ns indices)
  "Share repeated branches of a promotion graph during a single request."
  (let* ((jai-ts-mode-types--memo (or jai-ts-mode-types--memo (make-hash-table :test #'equal)))
         (jai-ts-mode-types--views (or jai-ts-mode-types--views (make-hash-table :test #'equal)))
         (key (list (jai-ts-mode-entry-file entry) (jai-ts-mode-entry-pos entry) ns indices
                    (length jai-ts-mode-types--path) jai-ts-mode-types--implicit-deref))
         (hit (gethash key jai-ts-mode-types--memo 'unknown)))
    (cond ((not (eq hit 'unknown)) hit)
          ;; Different type arguments can produce exponentially many paths
          ;; despite the depth limit.  Abort this lookup, never cache a
          ;; partial graph or exhaust the budget for a whole reference scan.
          ((null jai-ts-mode-types--remaining)
           (let ((jai-ts-mode-types--remaining 128))
             (catch 'jai-ts-mode-types--limit
               (jai-ts-mode-types--aggregate entry ns indices))))
          ((zerop jai-ts-mode-types--remaining) (throw 'jai-ts-mode-types--limit nil))
          (t (cl-decf jai-ts-mode-types--remaining)
             (puthash key (jai-ts-mode-types--expand entry ns indices) jai-ts-mode-types--memo)))))

(defun jai-ts-mode-types--expand (entry ns indices)
  "Expand aliases and promoted fields, retaining direct field precedence."
  ;; Wrapper(Wrapper(K)) can promote through the same declaration twice.
  (let ((key (list (jai-ts-mode-entry-file entry) (jai-ts-mode-entry-pos entry)
                   (and (jai-ts-mode-types--instance-p ns)
                        (jai-ts-mode-types--instance-bindings ns)))))
    (unless (or (member key jai-ts-mode-types--path) (>= (length jai-ts-mode-types--path) 24))
      (let ((jai-ts-mode-types--path (cons key jai-ts-mode-types--path))
            (origin (jai-ts-mode-types--origin entry ns))
            (locals (jai-ts-mode-types--locals entry)))
        (cond ((and (member (jai-ts-mode-entry-kind entry) '("const_declaration" "polymorphic_type"))
                    (not (jai-ts-mode-types--inline-p entry)))
               (jai-ts-mode-types--resolve (jai-ts-mode-types--declared-type entry) origin locals
                                           indices nil (jai-ts-mode-types--local-node entry)))
              ((zerop indices)
               ;; A using field is a receiver, even in a value initializer.
               (let* ((jai-ts-mode-types--implicit-deref t)
                      (direct (jai-ts-mode-types--members entry))
                      (using (seq-some #'jai-ts-mode-entry-using direct))
                      (scope (and using (jai-ts-mode-types--nested-scope (cons direct origin))))
                      ;; Sibling promotions share one lexical environment.
                      (site (and using (jai-ts-mode-types--local-node entry)))
                      promoted)
                 (dolist (field direct)
                   (when-let* ((filter (jai-ts-mode-entry-using field))
                               (base (or (jai-ts-mode-types-inline field (or scope origin))
                                         (jai-ts-mode-types--resolve (jai-ts-mode-entry-type field)
                                                                     (or scope origin) locals 0 nil site))))
                     ;; A direct member takes precedence only where it is
                     ;; guaranteed to exist alongside the using declaration.
                     (let ((context (or (jai-ts-mode-types--nested-scope base) (cdr base)))
                           (names (cl-loop for e in direct
                                           for branch = (jai-ts-mode-index-branch e)
                                           when (or (not branch)
                                                    (< (car branch) (jai-ts-mode-entry-pos field)
                                                       (cadr branch)))
                                           collect (jai-ts-mode-entry-name e))))
                       (dolist (child (car base))
                         (let ((name (jai-ts-mode-entry-name child)))
                           (when (and (not (member name names)) (jai-ts-mode-index--allowed filter name))
                             (push (cons child (jai-ts-mode-types--origin child context)) promoted)))))))
                 (if (null promoted) (cons direct origin)
                   ;; Keep type arguments on this lookup only.  The source
                   ;; entries may be shared by several specializations.
                   (setq promoted (delete-dups (nreverse promoted)))
                   (cons (append direct (mapcar #'car promoted))
                         (make-jai-ts-mode-types--instance :origin origin :promotions promoted))))))))))

(defun jai-ts-mode-types--type-parameter-p (entry)
  (and (equal (jai-ts-mode-entry-kind entry) "parameter")
       (eq (jai-ts-mode-entry-scope entry) 'member)
       (equal (jai-ts-mode-entry-type entry) "Type")))

(defun jai-ts-mode-types--nested-scope (base &optional mode)
  "Keep the type names visible from BASE.
MODE `qualified' includes type parameters for explicit selection.
MODE `siblings' also lets a field type refer to another field's type."
  (let* ((origin (cdr base))
         (nested (unless (eq (car-safe origin) 'module)
                   (seq-filter (lambda (entry)
                                 (or (and (eq mode 'qualified) (jai-ts-mode-types--type-parameter-p entry))
                                     (and (eq mode 'siblings)
                                          (equal (jai-ts-mode-entry-kind entry) "variable_declaration"))
                                     (member (jai-ts-mode-entry-kind entry)
                                             '("struct_declaration" "enum_declaration" "const_declaration"))))
                               (car base)))))
    (when nested (make-jai-ts-mode-types--instance :origin origin :nested nested))))

(defun jai-ts-mode-types--nested (name scope)
  (when (jai-ts-mode-types--instance-p scope)
    (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e)))
                (jai-ts-mode-types--instance-nested scope))))

(defun jai-ts-mode-types--initializer-slot (id)
  "Return (EXPRESSION . RESULT-INDEX) for ID, counting existing LHS slots too."
  (let ((decl (treesit-node-parent id)) names values rhs)
    (if (equal (treesit-node-type decl) "mixed_assignment")
        (dolist (child (treesit-node-children decl))
          (cond ((equal (treesit-node-type child) "=") (setq rhs t))
                ((and (treesit-node-check child 'named) (not (treesit-node-check child 'extra)))
                 (if rhs (push child values) (push child names)))))
      (dolist (child (treesit-node-children decl t))
        (pcase (treesit-node-field-name child)
          ("name" (push child names))
          ("value" (push child values)))))
    (when-let* ((index (seq-position (nreverse names) id #'treesit-node-eq)))
      (if (cdr values) (cons (nth index (nreverse values)) 0) (cons (car values) index)))))

(defun jai-ts-mode-types--initializer (id indices depth &optional use)
  "Infer the initializer for local ID, selecting its slot in a multiple return."
  (let* ((slot (jai-ts-mode-types--initializer-slot id))
         (value (car slot)))
    (when (and value (or (not use) (< (treesit-node-start value) (treesit-node-start use))))
      (jai-ts-mode-types--expression
       value (jai-ts-mode-visible-locals value (treesit-node-start value))
       indices (1+ depth) (cdr slot)))))

(defun jai-ts-mode-types--receiver (entry ns)
  "Follow an annotated value only when it qualifies another type, as in t.V."
  (if (and (member (jai-ts-mode-entry-kind entry) '("variable_declaration" "parameter"))
           (not (jai-ts-mode-types--type-parameter-p entry)))
      (let ((key (cons (jai-ts-mode-entry-file entry) (jai-ts-mode-entry-pos entry))))
        (unless (or (member key jai-ts-mode-types--path) (>= (length jai-ts-mode-types--path) 24))
          (let ((jai-ts-mode-types--path (cons key jai-ts-mode-types--path)))
            (if-let* ((type (jai-ts-mode-types--declared-type entry)))
                (jai-ts-mode-types--resolve type (jai-ts-mode-types--origin entry ns)
                                            (jai-ts-mode-types--locals entry) 0 nil
                                            (jai-ts-mode-types--local-node entry))
              (when (and (eq (jai-ts-mode-entry-scope entry) 'local)
                         (equal (jai-ts-mode-entry-kind entry) "variable_declaration"))
                (jai-ts-mode-types--initializer (jai-ts-mode-types--local-node entry) 0 0))))))
    (jai-ts-mode-types--specialize entry ns 0)))

(defun jai-ts-mode-types--promoted-type-p (entry)
  "Whether promoted ENTRY can denote a type rather than a value."
  (pcase (jai-ts-mode-entry-kind entry)
    ((or "enum_declaration" "struct_declaration" "import") t)
    ("const_declaration" (and (jai-ts-mode-index-hydrate entry)
                              (jai-ts-mode-entry-alias-p entry)))))

(defun jai-ts-mode-types--qualified (names namespace locals &optional base node)
  "Look up NAMES through imports or nested types, starting at BASE if given.
Promotions change the head's namespace, never the caller's type arguments."
  ;; Qualifiers and using receivers permit implicit dereference even
  ;; when the final type is required to be a non-pointer enum.
  (let* ((jai-ts-mode-types--implicit-deref t)
         (head (unless base (pop names)))
         (promoted (and head node (not namespace) (not (assoc head locals))
                        (jai-ts-mode-using-selection head node)))
         (entries
          (cond (base nil)
                (promoted
                 (setq namespace (cdr promoted))
                 (when (and (length= (car promoted) 1)
                            (jai-ts-mode-types--promoted-type-p (caar promoted)))
                   (car promoted)))
                ((jai-ts-mode-types--instance-p namespace) (jai-ts-mode-types--nested head namespace))
                (t (jai-ts-mode-types--lookup head namespace locals node)))))
    (while (and names (or base (length= entries 1)))
      (let ((entry (car entries)) (name (pop names)))
        (if-let* ((file (and entry (jai-ts-mode-index--entry-current-p entry)
                             (jai-ts-mode-index-target entry))))
            (setq namespace (cons 'module file)
                  entries (jai-ts-mode-types--lookup name namespace locals))
          (setq namespace (jai-ts-mode-types--nested-scope
                           (or base (jai-ts-mode-types--receiver entry namespace)) 'qualified)
                entries (jai-ts-mode-types--nested name namespace)
                base nil))))
    (when (and (null names) (length= entries 1))
      (cons (car entries) namespace))))

(defun jai-ts-mode-types--type-scope (name scope)
  "Walk out of aggregate scopes until NAME is bound or a source scope remains."
  (while (and (jai-ts-mode-types--instance-p scope)
              (not (assoc name (jai-ts-mode-types--instance-bindings scope)))
              (not (jai-ts-mode-types--nested name scope)))
    (setq scope (jai-ts-mode-types--instance-origin scope)))
  scope)

(defun jai-ts-mode-types--type-head (type namespace)
  "Read (POINTERS NAMES ARGUMENTS SCOPE BINDING) for TYPE in NAMESPACE.
Remove alignment from the head, preserving the original argument text."
  (let* ((open (and (string-suffix-p ")" type) (string-search "(" type)))
         (head (replace-regexp-in-string (rx (+ (or space "\\"))) "" (substring type 0 open))))
    (when (string-match (rx bos (group (* "*")) (group (+ (any alnum "_"))
                                                      (* "." (+ (any alnum "_")))) eos) head)
      (let* ((stars (length (match-string 1 head)))
             (names (split-string (match-string 2 head) "\\."))
             (scope (jai-ts-mode-types--type-scope (car names) namespace))
             (binding (and (jai-ts-mode-types--instance-p scope)
                           (assoc (car names) (jai-ts-mode-types--instance-bindings scope)))))
        (list stars names (and open (substring type (1+ open) -1)) scope binding)))))

(defun jai-ts-mode-types--binding-site (instance type)
  "Return (TYPE NAMESPACE LOCALS NODE CALL) for a binding of INSTANCE.
Explicit arguments come from the caller, defaults from the declaration.
A value parameter masks other names without providing a type."
  (cond ((eq type :value) nil)
        ((consp type)
         (list (cadr type) instance (jai-ts-mode-types--locals (car type))
               (jai-ts-mode-types--local-node (car type)) nil))
        (t (list type (jai-ts-mode-types--instance-caller instance)
                 (jai-ts-mode-types--instance-locals instance)
                 (jai-ts-mode-types--instance-node instance)
                 (jai-ts-mode-types--instance-call instance)))))

(defun jai-ts-mode-types--nominal-binding (scope binding mode &optional depth params)
  "Follow BINDING in SCOPE without losing pointer depth or masking defaults."
  (when-let* ((site (jai-ts-mode-types--binding-site scope binding)))
    (pcase-let ((`(,type ,namespace ,locals ,node ,call) site))
      (jai-ts-mode-types--nominal
       type namespace locals node mode (and depth (1+ depth))
       (cond (call (jai-ts-mode-entry-parameters (car call)))
             ((stringp binding) params))))))

(defun jai-ts-mode-types--nominal-struct (entry scope text caller locals node mode depth params)
  "Identify ENTRY and, when provable, its concrete struct type arguments.
A bare formal accepts every specialization.  Keep an incomplete actual's
outer identity for that case, but never treat it as a concrete argument."
  (let ((id (list 0 (jai-ts-mode-entry-file entry) (jai-ts-mode-index-position entry))))
    (cond
     ((and (not text) (not mode)) id)
     ((not (and (jai-ts-mode-index-hydrate entry) (jai-ts-mode-index--entry-current-p entry))) nil)
     ((not (jai-ts-mode-entry-parameters entry)) (unless text id))
     (t
      (let* ((instance (jai-ts-mode-types--struct-instance
                        entry scope text caller locals nil node))
             (args (and instance (not (eq mode 'instance))
                        (cl-loop for (_ . binding) in (jai-ts-mode-types--instance-bindings instance)
                                 for arg = (jai-ts-mode-types--nominal-binding
                                            instance binding 'argument depth params)
                                 unless arg return nil
                                 collect arg))))
        (cond ((eq mode 'instance) (and instance (append id (list instance))))
              (args (append id (list args)))
              ((eq mode t) id)))))))

(defvar jai-ts-mode-types--nominal-remaining nil
  "Expansion budget shared by all branches of one nominal type.")

(defun jai-ts-mode-types--nominal (type namespace locals node &optional mode depth params)
  "Identify a struct by pointer depth, file, position and type arguments.
MODE is nil for formals, t for actuals or `argument' for a type argument.
Use `instance' to retain the argument scopes for struct pattern inference.
PARAMS are procedure bindings which may shadow names inside applications."
  (cond
   ((not type) nil)
   ((not depth)
    (let ((jai-ts-mode-types--nominal-remaining 128))
      (jai-ts-mode-types--nominal type namespace locals node mode 0 params)))
   ((and (< depth 12) (> jai-ts-mode-types--nominal-remaining 0))
    (cl-decf jai-ts-mode-types--nominal-remaining)
    (setq type (string-trim type))
    (pcase (jai-ts-mode-types--type-head type namespace)
      (`(,stars ,names ,args ,scope ,binding)
       (let ((name (car names)) base)
         (unless (or (and args (jai-ts-mode-types--qualified-parts type))
                     (and params (or (assoc name params) (jai-ts-mode-call--binding params name)))
                     (and node (not namespace) (not (assoc name locals))
                          (jai-ts-mode-types--enclosing-parameter name node)))
           (if binding
               (unless (or args (cdr names))
                 (setq base (jai-ts-mode-types--nominal-binding scope (cdr binding) mode depth params)))
             (when-let* ((target (jai-ts-mode-types--qualified names scope locals nil node))
                         (entry (car target)))
               (setq base
                     (pcase (jai-ts-mode-entry-kind entry)
                       ("struct_declaration"
                        (jai-ts-mode-types--nominal-struct
                         entry (cdr target) args namespace locals node mode depth params))
                       ("const_declaration"
                        (unless args
                          (jai-ts-mode-types--nominal
                           (jai-ts-mode-types--declared-type entry)
                           (jai-ts-mode-types--origin entry (cdr target))
                           (jai-ts-mode-types--locals entry) (jai-ts-mode-types--local-node entry)
                           mode (1+ depth))))))))
           (when base (cons (+ stars (car base)) (cdr base))))))))))

(defun jai-ts-mode-types--nominal-match (actual formal)
  "Return t, nil, or :unknown for ACTUAL against FORMAL."
  (cond ((not formal) :unknown)
        ((not (and (= (car actual) (car formal))
                   (equal (nth 1 actual) (nth 1 formal))
                   (= (nth 2 actual) (nth 2 formal)))) nil)
        ((not (nth 3 formal)) t)
        ((not (nth 3 actual)) :unknown)
        (t (equal (nth 3 actual) (nth 3 formal)))))

(defun jai-ts-mode-types--inner (node)
  "Skip comments before a parenthesized expression."
  (seq-find (lambda (n) (not (treesit-node-check n 'extra))) (treesit-node-children node t)))

(defun jai-ts-mode-types--select-member (expr obj)
  "Return the entries for EXPR's member and its type scope in resolved OBJ."
  (let* ((name (jai-ts-mode--identifier (treesit-node-child-by-field-name expr "member")))
         (entries (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e))) (car obj)))
         (type (and entries (jai-ts-mode-entry-type (car entries))))
         (mode (and type (string-search "." type) 'siblings)))
    (cons entries (or (jai-ts-mode-types--nested-scope obj mode) (cdr obj)))))

(defvar jai-ts-mode-types--resolving-operand nil
  "Prevent a receiver initializer from recursively narrowing field arguments.")

(defun jai-ts-mode-types--operand-declaration (node locals mode)
  "Resolve a unique annotated value in its own lexical or aggregate scope."
  (let* ((member (equal (treesit-node-type node) "member_expression"))
         (name (unless member (jai-ts-mode--identifier node)))
         (selected
          (cond
           ((and name (assoc name locals)) (list (jai-ts-mode-types--lookup name nil locals node)))
           (jai-ts-mode-types--resolving-operand nil)
           (t
            (let ((jai-ts-mode-types--resolving-operand t))
              (if member
                  (jai-ts-mode-types--select-member
                   node (jai-ts-mode-types--expression
                         (treesit-node-child-by-field-name node "object") locals 0 0))
                (jai-ts-mode-types--select name node locals)))))))
    (when-let* (((length= (car selected) 1))
                (entry (caar selected))
                ((member (jai-ts-mode-entry-kind entry) '("parameter" "variable_declaration"))))
      (if-let* ((type (jai-ts-mode-types--declared-type entry)))
          (jai-ts-mode-types--nominal
           type (jai-ts-mode-types--origin entry (cdr selected))
           (jai-ts-mode-types--locals entry) (jai-ts-mode-types--local-node entry) mode)
        (when (and (eq mode t) (not jai-ts-mode-types--resolving-operand)
                   (eq (jai-ts-mode-entry-scope entry) 'local)
                   (equal (jai-ts-mode-entry-kind entry) "variable_declaration"))
          (jai-ts-mode-types--initializer-nominal (jai-ts-mode-types--local-node entry)))))))

(defun jai-ts-mode-types--operand (node locals &optional mode)
  "Identify an operand, accounting for address and dereference.
For MODE `instance', require an annotated operand and retain its bindings."
  (let ((delta 0))
    (while (pcase (treesit-node-type node)
             ("parenthesized_expression" (setq node (jai-ts-mode-types--inner node)))
             ("member_expression"
              (when (jai-ts-mode-index-child node "postfix_dereference")
                (cl-decf delta)
                (setq node (treesit-node-child-by-field-name node "object"))))
             ("unary_expression"
              (let ((op (treesit-node-text (treesit-node-child-by-field-name node "operator") t)))
                (when (member op '("*" "<<"))
                  (cl-incf delta (if (equal op "*") 1 -1))
                  (setq node (treesit-node-child-by-field-name node "operand")))))))
    (when-let* ((base
                 (pcase (treesit-node-type node)
                   ((or "identifier" "member_expression")
                    (jai-ts-mode-types--operand-declaration node locals (or mode t)))
                   ("call_expression"
                    (unless mode (jai-ts-mode-types--call-nominal node locals 0)))
                   ((or "cast_expression" "struct_literal")
                    (jai-ts-mode-types--nominal
                     (treesit-node-text (treesit-node-child-by-field-name node "type") t)
                     nil locals node (or mode t)))))
                ((>= (+ delta (car base)) 0)))
      (cons (+ delta (car base)) (cdr base)))))

(defun jai-ts-mode-types--signature-nominal (entry type view &optional actual)
  "Resolve a parameter or result TYPE in ENTRY's declaration scope."
  (when-let* (((not (or (eq (jai-ts-mode-entry-scope entry) 'member)
                         (jai-ts-mode-index-branch entry))))
              (type))
    (let ((origin (jai-ts-mode-types--source-origin entry nil view)))
      (jai-ts-mode-types--nominal type origin (jai-ts-mode-types--locals entry)
                                  (jai-ts-mode-types--local-node entry) actual nil
                                  (jai-ts-mode-entry-parameters entry)))))

(defun jai-ts-mode-types--formal (entry param view)
  "Resolve PARAM's type in ENTRY's declaration scope."
  (jai-ts-mode-types--signature-nominal entry (jai-ts-mode-param-formal param) view))

(defun jai-ts-mode-types--call-view (call locals &optional selected)
  "Find the declaration view for CALL, retaining SELECTED's promotion scope.
A qualified factory must have a module receiver.  A method cannot fall
through to the caller's global overloads."
  (let* ((fn (treesit-node-child-by-field-name call "function"))
         (direct (equal (treesit-node-type fn) "identifier"))
         (name (and direct (jai-ts-mode--identifier fn)))
         (scope (cdr (or selected (and direct (jai-ts-mode-types--select name fn locals))))))
    (cond
     ((eq (car-safe scope) 'module) (jai-ts-mode-types--view scope))
     ((equal (treesit-node-type fn) "member_expression")
      (when-let* ((obj (treesit-node-child-by-field-name fn "object"))
                  ((equal (treesit-node-type obj) "identifier"))
                  (entries (car (jai-ts-mode-types--select (jai-ts-mode--identifier obj) obj locals)))
                  ((length= entries 1))
                  (root (jai-ts-mode-index-target (car entries))))
        (jai-ts-mode-types--view (cons 'module root))))
     (t (let ((imports (jai-ts-mode-index-local-imports call)))
          (if (and imports name (gethash name imports)) imports
            (jai-ts-mode-types--view nil)))))))

(defvar jai-ts-mode-types--resolving-call nil
  "Prevent recursive call narrowing while identifying a factory result.")

(defun jai-ts-mode-types--dependent-nominal (entry names view call locals)
  "Resolve a two-part dependent return such as table.Value_Type."
  (when-let* (((length= names 2))
              (params (jai-ts-mode-entry-parameters entry))
              (param (assoc (car names) params))
              (value (jai-ts-mode-call--argument params call param))
              (formal (jai-ts-mode-types--formal entry param view))
              (actual (jai-ts-mode-types--operand value locals 'instance))
              (instance (nth 3 actual))
              ((equal (butlast actual) formal))
              (binding (assoc (cadr names) (jai-ts-mode-types--instance-bindings instance))))
    (jai-ts-mode-types--nominal-binding instance (cdr binding) t)))

(defun jai-ts-mode-types--factory-result (entry call slot view locals)
  "Identify one viable result of ENTRY at CALL, preserving pointer depth.
An unsupported signature or stale declaration must prevent consensus."
  (when-let* ((result (nth slot (jai-ts-mode-entry-returns entry)))
              (head (jai-ts-mode-types--type-head (string-trim result) nil))
              ((let* ((params (jai-ts-mode-entry-parameters entry))
                      (pairs (jai-ts-mode-call--match params (jai-ts-mode-call--arguments call))))
                 (jai-ts-mode-call--viable-p params pairs locals t))))
    (let* ((names (nth 1 head))
           (generic (jai-ts-mode-call-generic entry call result 0 t))
           (base
            (cond
             ((eq generic :unresolved) nil)
             ((stringp (car generic))
              (jai-ts-mode-types--nominal (car generic) nil locals call t))
             ((consp (car generic))
              (jai-ts-mode-types--struct-argument (car generic) 0 locals call t))
             (generic
              (when-let* ((operand (jai-ts-mode-types--operand (car generic) locals))
                          ((>= (car operand) (cdr generic))))
                (cons (- (car operand) (cdr generic)) (cdr operand))))
             ((and (cdr names) (not (nth 2 head)))
              (jai-ts-mode-types--dependent-nominal entry names view call locals)))))
      (if base (cons (+ (car head) (car base)) (cdr base))
        (unless generic
          (jai-ts-mode-types--signature-nominal entry result view t))))))

(defun jai-ts-mode-types--call-nominal (call locals slot)
  "Identify result SLOT only when all possible callees agree.
Only module aliases can supply qualified factory names.  Never resolve
a method in the caller's global scope."
  (when-let* (((not (or jai-ts-mode-types--resolving-call
                        jai-ts-mode-types--resolving-operand
                        (treesit-node-check call 'has-error))))
              (fn (treesit-node-child-by-field-name call "function"))
              (jai-ts-mode-types--resolving-call t)
              (selected (if (equal (treesit-node-type fn) "identifier")
                            (jai-ts-mode-types--select (jai-ts-mode--identifier fn) fn locals)
                          (list nil)))
              (view (jai-ts-mode-types--call-view call locals selected))
              (entries
               (pcase (treesit-node-type fn)
                 ("identifier" (car selected))
                 ("member_expression"
                  (jai-ts-mode-index-call-entries
                   (jai-ts-mode--identifier (treesit-node-child-by-field-name fn "member")) view))))
              ;; Reject unknown signatures before arity filtering could
              ;; discard an alias in an alternative #if branch.
              ((cl-loop for e in entries
                        always (and (equal (jai-ts-mode-entry-kind e) "procedure_declaration")
                                    (not (eq (jai-ts-mode-entry-scope e) 'member))
                                    (not (jai-ts-mode-index-branch e)))))
              (matches (jai-ts-mode-call-filter entries call locals t selected)))
    (let ((types (delete-dups
                  (cl-loop for e in matches
                           collect (jai-ts-mode-types--factory-result e call slot view locals)))))
      (when (length= types 1) (car types)))))

(defun jai-ts-mode-types--initializer-nominal (id)
  "Infer ID from a direct factory call in its declaration scope."
  (when-let* ((slot (jai-ts-mode-types--initializer-slot id))
              (call (car slot))
              ((equal (treesit-node-type call) "call_expression")))
    (jai-ts-mode-types--call-nominal
     call (jai-ts-mode-visible-locals call (treesit-node-start call)) (cdr slot))))

(defun jai-ts-mode-types-narrow (matches args locals call &optional selected)
  "Prefer matching struct overloads, retaining unproven candidates.
Eliminate a mismatch only when this argument provides an exact match.
If different arguments rule out every overload, retain the original set."
  (let ((jai-ts-mode-types--views (or jai-ts-mode-types--views (make-hash-table :test #'equal)))
        (jai-ts-mode-types--overload-views (make-hash-table :test #'equal))
        (entries (mapcar #'car matches))
        view excluded)
    (dolist (arg args)
      (when-let* ((value (cdr arg))
                  ;; A match and a conflict require two comparable formals.
                  ;; In particular, do not re-infer each nested f(f(x))
                  ;; while comparing unconstrained $T overloads.
                  ((>= (cl-loop for (_ . pairs) in matches
                                for param = (car (rassq value pairs))
                                for type = (jai-ts-mode-param-formal param)
                                count (and type (not (jai-ts-mode-param-variadic-p param))
                                           (string-match-p (rx bos (* (or space "*" "\\"))
                                                               (any alnum "_")) type)))
                       2))
                  (actual (jai-ts-mode-types--operand value locals)))
        (unless view (setq view (jai-ts-mode-types--call-view call locals selected)))
        (let (matched conflicts)
          (pcase-dolist (`(,entry . ,pairs) matches)
            (when-let* ((param (car (rassq value pairs)))
                        ((not (jai-ts-mode-param-variadic-p param)))
                        (formal (and view (jai-ts-mode-types--formal entry param view))))
              (pcase (jai-ts-mode-types--nominal-match actual formal)
                ('t (setq matched t))
                ('nil (push entry conflicts)))))
          (when matched (setq excluded (nconc conflicts excluded))))))
    (or (and excluded (seq-remove (lambda (e) (memq e excluded)) entries)) entries)))

(defun jai-ts-mode-types--type-arguments (text)
  "Read (NAME . ARGUMENT) pairs from TEXT, or :invalid on a syntax error.
Use plain splitting for simple positional arguments.  For richer syntax,
parse just the argument list.  The type may come from an unopened file so
the original syntax nodes need not exist."
  (cond
   ((string-blank-p text) nil)
   ((string-match-p (rx bos (* space) (+ (any alnum "_.*[]"))
                        (* (* space) "," (* space) (+ (any alnum "_.*[]")))
                        (* space) (? "," (* space)) eos) text)
    (let ((values (split-string text "," nil "[ \t\r\n]+")))
      (when (equal (car (last values)) "") (setq values (butlast values)))
      (mapcar (lambda (v) (cons nil v)) values)))
   ;; A reference scan can visit the same specialization hundreds of times.
   ;; Aggregate keys are lists.  Only argument strings use bare text keys.
   (jai-ts-mode-types--memo
    (or (gethash text jai-ts-mode-types--memo)
        (puthash text (jai-ts-mode-types--parse-arguments text) jai-ts-mode-types--memo)))
   (t (jai-ts-mode-types--parse-arguments text))))

(defun jai-ts-mode-types--parse-arguments (text)
  "Parse nontrivial struct arguments in TEXT without retaining syntax nodes."
  (with-temp-buffer
    (insert "x: G(" text ");")
    (let* ((root (treesit-parser-root-node (treesit-parser-create 'jai)))
           (decl (treesit-node-child root 0 t))
           (type (treesit-node-child-by-field-name decl "type"))
           (app (jai-ts-mode-index-child type "parameterized_type"))
           (params (jai-ts-mode-index-child app "assignment_parameters")))
      (if (or (not params) (treesit-node-check root 'has-error)
              (/= (treesit-node-end app) (1- (point-max)))
              ;; A context override is not another struct argument.
              (seq-some (lambda (n) (equal (treesit-node-type n) ",,"))
                        (treesit-node-children params)))
          :invalid
        (cl-loop for (name . value) in (jai-ts-mode-call--arguments app)
                 collect (cons name (jai-ts-mode-index-type-argument value)))))))

(defun jai-ts-mode-types--bindings (entry args)
  "Bind ARGS to ENTRY's struct parameters, or return nil for invalid arity.
A named argument resets the next positional slot.  Value parameters mask
unrelated names, but are never interpreted as types.  Defaults retain
their declaration environment."
  (unless (eq args :invalid)
    (catch 'invalid
      (let* ((params (jai-ts-mode-entry-parameters entry))
             (remaining params) supplied bindings)
        (pcase-dolist (`(,name . ,value) args)
          (when name (setq remaining (memq (assoc name params) params)))
          (let ((param (pop remaining)))
            (when (or (not param) (not value) (assq param supplied))
              (throw 'invalid nil))
            (push (cons param value) supplied)))
        (dolist (param params)
          (let ((name (jai-ts-mode-param-name param))
                (arg (cdr (assq param supplied)))
                (default (jai-ts-mode-param-default param)))
            (when (or (not name) (assoc name bindings) (jai-ts-mode-param-variadic-p param) (not (or arg default)))
              (throw 'invalid nil))
            (push (cons name (cond ((not (equal (jai-ts-mode-param-pattern param) "Type")) :value)
                                   (arg arg)
                                   (t (list entry default))))
                  bindings)))
        bindings))))

(defun jai-ts-mode-types--specialize (entry ns indices &optional text caller locals call node)
  "Follow ENTRY in NS, applying defaults also on intermediate qualifiers."
  (cond ((and (zerop indices) (equal (jai-ts-mode-entry-kind entry) "struct_declaration"))
         (jai-ts-mode-types--instantiate entry ns text caller locals call node))
        ((and (not text) (jai-ts-mode-types--type-parameter-p entry))
         (let ((scope (jai-ts-mode-types--origin entry ns)) binding)
           (while (and (jai-ts-mode-types--instance-p scope)
                       (not (setq binding (assoc (jai-ts-mode-entry-name entry)
                                                 (jai-ts-mode-types--instance-bindings scope)))))
             (setq scope (jai-ts-mode-types--instance-origin scope)))
           (when binding (jai-ts-mode-types--actual scope (cdr binding) indices))))
        ((not text) (jai-ts-mode-types--aggregate entry ns indices))))

(defun jai-ts-mode-types--struct-instance (entry ns text caller locals call node)
  "Bind the arguments of struct ENTRY, interpreting defaults in NS.
A bare procedure parameter matches every specialization.  Keep its known
fields but mask unbound names so they cannot resolve to unrelated globals."
  (let* ((params (jai-ts-mode-entry-parameters entry))
         (bindings
          (cond
           (text (jai-ts-mode-types--bindings entry (jai-ts-mode-types--type-arguments text)))
           ((or (and node (member (treesit-node-type (treesit-node-parent node))
                                  '("parameter" "polymorphic_type")))
                (not (seq-every-p #'jai-ts-mode-param-default params)))
            (mapcar (lambda (p) (cons (jai-ts-mode-param-name p) :value)) params))
           (t (jai-ts-mode-types--bindings entry nil)))))
    (when bindings
      (make-jai-ts-mode-types--instance
       :origin (jai-ts-mode-types--origin entry ns)
       :bindings bindings :caller caller :locals locals :call (and text call) :node node))))

(defun jai-ts-mode-types--instantiate (entry ns text caller locals call node)
  "Resolve struct ENTRY with argument TEXT, or a bare type when TEXT is nil."
  (when (or (numberp (jai-ts-mode-entry-line entry))
            (jai-ts-mode-types--members entry))
    (if (not (jai-ts-mode-entry-parameters entry))
        (unless text (jai-ts-mode-types--aggregate entry ns 0))
      (when-let* ((instance (jai-ts-mode-types--struct-instance entry ns text caller locals call node)))
        (jai-ts-mode-types--aggregate entry instance 0)))))

(defun jai-ts-mode-types--generic-value (binding type indices locals depth node)
  "Resolve BINDING without discarding pointer layers still present in TYPE.
A generic return and an argument nested inside it follow the same rule."
  (when (and (not (eq binding :unresolved))
             (or jai-ts-mode-types--implicit-deref
                 (<= (length (cdr (jai-ts-mode-call--type-pattern type))) indices)))
    (jai-ts-mode-types--argument binding locals depth node)))

(defun jai-ts-mode-types--actual (instance type indices)
  "Interpret TYPE at its application site, or in INSTANCE for a default."
  ;; A qualified argument can refer back to the same instance via an
  ;; alias or variable, even after the receiver's expansion has returned.
  (unless (or (eq type :value) (and (consp type) (memq type jai-ts-mode-types--path))
              (>= (length jai-ts-mode-types--path) 24))
    (let ((jai-ts-mode-types--path (cons type jai-ts-mode-types--path)))
      (pcase-let* ((`(,text ,namespace ,locals ,node ,call)
                    (jai-ts-mode-types--binding-site instance type))
                   (generic (and call (jai-ts-mode-call-generic (nth 0 call) (nth 1 call) text indices))))
        (if generic
            (jai-ts-mode-types--generic-value generic text indices (nth 2 call) (nth 3 call) (nth 1 call))
          (jai-ts-mode-types--resolve text namespace locals indices call node))))))

(defun jai-ts-mode-types--qualified-parts (type)
  "Reuse parsed qualifiers of TYPE within a reference scan."
  (when (string-match-p (rx ")" (* space) (or "." "/*" "//")) type)
    (if (not jai-ts-mode-types--memo)
        (jai-ts-mode-types--parse-qualified type)
      ;; The qualifier may be inside an argument, as in Box(Table(K,V).Entry).
      ;; Cache that negative result too.
      (let* ((key (cons 'qualified type))
             (hit (gethash key jai-ts-mode-types--memo :absent)))
        (if (eq hit :absent)
            (puthash key (jai-ts-mode-types--parse-qualified type) jai-ts-mode-types--memo)
          hit)))))

(defun jai-ts-mode-types--parse-qualified (type)
  "Split TYPE at the first applied qualifier, as in Table(K, V).Entry.
Walk only the outer type, ignoring dots in arguments, strings and comments.
Return the first application and following (NAME . ARGUMENT-TEXT) pairs."
  (with-temp-buffer
    (insert "x: " (string-trim-left type (rx (+ "*" (* space)))) ";")
    (let* ((root (treesit-parser-root-node (treesit-parser-create 'jai)))
           (decl (treesit-node-child root 0 t))
           (types (treesit-node-child-by-field-name decl "type"))
           (part (treesit-node-child types 0 t))
           tail first rest)
      (unless (treesit-node-check root 'has-error)
        (while part
          (let (args)
            (when (equal (treesit-node-type part) "parameterized_type")
              (when tail (setq first part rest tail))
              (setq args (substring (treesit-node-text
                                     (jai-ts-mode-index-child part "assignment_parameters") t) 1 -1)
                    part (treesit-node-child part 0 t)))
            (if (equal (treesit-node-type part) "member_type")
                (progn
                  (push (cons (jai-ts-mode--identifier (treesit-node-child-by-field-name part "member"))
                              args) tail)
                  (setq part (treesit-node-child part 0 t)))
              (setq part nil))))
        (when first (cons (treesit-node-text first t) rest))))))

(defun jai-ts-mode-types--builtin (layout &optional element namespace locals call node)
  "Read LAYOUT from the SDK, never from a shadowing application declaration.
Keep ELEMENT in its original scope.  The SDK's data pointer describes the
storage layout and does not specify the element type of a Jai array."
  (when-let* ((sdk (or jai-ts-mode-jai-directory (jai-ts-mode-index--detect-directory)))
              (file (expand-file-name (if (equal layout "Context_Base")
                                          "modules/Runtime_Support.jai"
                                        "modules/Preload.jai") sdk))
              ((not (file-remote-p file)))
              (module (cons 'module file))
              (entries (jai-ts-mode-types--lookup layout module nil))
              ((length= entries 1))
              (entry (car entries))
              ((equal (jai-ts-mode-entry-kind entry)
                      (if (member layout '("Operating_System_Tag" "CPU_Tag"))
                          "enum_declaration" "struct_declaration")))
              (members (jai-ts-mode-types--members entry)))
    (if element
        (cons members (make-jai-ts-mode-types--instance
                       :origin (list 'inside file file) :element element :caller namespace
                       :locals locals :call call :node node))
      ;; Type_Info_Struct and its siblings promote Type_Info through #as.
      (jai-ts-mode-types--aggregate entry module 0))))

(defvar-local jai-ts-mode-types--context-fields nil
  "Local #add_context declarations at a specific buffer revision.")

(defun jai-ts-mode-types--context-additions ()
  "Read direct top-level #add_context fields without retaining parser nodes."
  (let ((key (list (buffer-chars-modified-tick) buffer-file-name (point-min) (point-max))))
    (unless (equal key (car jai-ts-mode-types--context-fields))
      (let ((case-fold-search nil) fields)
        (save-excursion
          (goto-char (point-min))
          (while (search-forward "#add_context" nil t)
            (let* ((token (treesit-node-at (1- (point)) 'jai))
                   (decl (treesit-node-parent token)))
              (when (and (equal (treesit-node-type token) "compiler_directive")
                         (equal (treesit-node-text token t) "#add_context")
                         (member (treesit-node-type decl) '("variable_declaration" "const_declaration"))
                         (equal (treesit-node-type (treesit-node-parent decl)) "source_file"))
                (dolist (id (treesit-node-children decl t))
                  (when (jai-ts-mode-declaration-name-p id)
                    (push (jai-ts-mode-index--entry decl id buffer-file-name 'member) fields)))))))
        (setq jai-ts-mode-types--context-fields (cons key (nreverse fields)))))
    (cdr jai-ts-mode-types--context-fields)))

(defun jai-ts-mode-types--masked-p (name node locals)
  "Check for a local NAME even when its binding or promotion is ambiguous."
  (or (assoc name locals)
      (jai-ts-mode-using-selection name node)))

(defun jai-ts-mode-types--builtin-value (node locals)
  "Resolve compiler values without evaluating a platform or running Jai."
  (let ((name (jai-ts-mode--identifier node)))
    (when (and (member name '("OS" "CPU" "context"))
               (not (jai-ts-mode-types--masked-p name node locals)))
      (pcase name
        ("OS" (jai-ts-mode-types--builtin "Operating_System_Tag"))
        ("CPU" (jai-ts-mode-types--builtin "CPU_Tag"))
        ("context"
         (let ((base (jai-ts-mode-types--builtin "Context_Base"))
               (added (jai-ts-mode-types--context-additions)))
           ;; Runtime fields and source extensions retain distinct type scopes.
           (cond ((not added) base)
                 ((not base) (list added))
                 (t (cons (append added (car base))
                          (make-jai-ts-mode-types--instance
                           :promotions (mapcar (lambda (e) (cons e (cdr base))) (car base))))))))))))

(defun jai-ts-mode-types--type-info (call locals select)
  "Resolve an unshadowed type_info CALL using the named type's Preload layout.
SELECT looks up the argument at its source site, including qualified names.
Never infer a layout from the members used on the result."
  (when-let* (((not (treesit-node-check call 'has-error)))
              ;; The ordinary argument reader stops at a context override.
              (params (jai-ts-mode-index-child call "assignment_parameters"))
              ((not (seq-some (lambda (n) (equal (treesit-node-type n) ",,"))
                              (treesit-node-children params))))
              (args (jai-ts-mode-call--arguments call))
              ((and (length= args 1) (not (caar args))))
              (arg (cdar args)))
    (let* ((entries (car (funcall select arg)))
           (name (and (equal (treesit-node-type arg) "identifier") (jai-ts-mode--identifier arg)))
           (layout
            (cond
             ((length= entries 1)
              (pcase (jai-ts-mode-entry-kind (car entries))
                ("struct_declaration" "Type_Info_Struct")
                ("enum_declaration" "Type_Info_Enum")))
             ((and name (not entries) (not (jai-ts-mode-types--masked-p name call locals)))
              (pcase name
                ((or "int" "s8" "s16" "s32" "s64" "u8" "u16" "u32" "u64") "Type_Info_Integer")
                ((or "float" "float32" "float64") "Type_Info_Float")
                ("string" "Type_Info_String")
                ((or "bool" "void" "Type") "Type_Info"))))))
      ;; Ambiguous promotions deliberately have an empty entry list.
      (when (and layout (not (jai-ts-mode-types--masked-p "type_info" call locals)))
        (jai-ts-mode-types--builtin layout)))))

(defun jai-ts-mode-types--consensus (types)
  "Return the common result of distinct overload TYPES.
Arrays may share a layout even when element bindings are different.
Keep each binding until a use of .data can resolve the element."
  (if (length= types 1) (car types)
    (when (and types
               (cl-loop for (fields . ns) in types
                        always (and (eq fields (caar types))
                                    (jai-ts-mode-types--instance-p ns)
                                    (jai-ts-mode-types--instance-element ns))))
      (cons (caar types)
            (make-jai-ts-mode-types--instance
             :origin (jai-ts-mode-types--instance-origin (cdar types))
             :element (mapcar #'cdr types))))))

(defun jai-ts-mode-types--data (array indices)
  "Follow the typed data pointer of ARRAY through INDICES subscripts."
  (let ((element (jai-ts-mode-types--instance-element array)))
    (if (stringp element)
        (jai-ts-mode-types--actual array element indices)
      (jai-ts-mode-types--consensus
       (delete-dups (mapcar (lambda (a) (jai-ts-mode-types--data a indices)) element))))))

(defconst jai-ts-mode-types--array-prefix
  (rx bos (* "*" (* space)) "[" (group (* (not (any "]")))) "]" (* space)
      (group (+ anything)) eos))

(defun jai-ts-mode-types--resolve (type namespace locals indices &optional call node)
  "Resolve an explicit TYPE with INDICES subscripts, retaining module context.
NODE is the source site of the type, for imports in enclosing blocks."
  (when type
    (let ((jai-ts-mode-types--views (or jai-ts-mode-types--views
                                        (make-hash-table :test #'equal))))
      ;; Preserve strings, comments and token boundaries inside applications.
      (setq type (string-trim type))
      ;; Inside a procedure a variadic parameter is an array view.
      (when (string-prefix-p ".." type) (setq type (concat "[]" (substring type 2))))
      ;; Array bounds may themselves contain calls.
      (while (and (> indices 0)
                  (string-match (rx bos (or (seq "[" (* (not (any "]"))) "]") "*") (* space)) type))
        (setq type (substring type (match-end 0)) indices (1- indices)))
      (let ((case-fold-search nil))
        (cond
         ((and (not jai-ts-mode-types--implicit-deref) (string-prefix-p "*" type)) nil)
         ((and (zerop indices) (string-match jai-ts-mode-types--array-prefix type))
          (jai-ts-mode-types--builtin
           (if (equal (string-trim (match-string 1 type)) "..") "Resizable_Array" "Array_View_64")
           (match-string 2 type) namespace locals call node))
         ((and (zerop indices) (string-match-p (rx bos (* "*" (* space)) "string" eos) type))
          (jai-ts-mode-types--builtin "Newstring"))
         ((and (zerop indices) (string-match-p (rx bos (* "*" (* space)) "Any" eos) type)
               ;; A generic parameter or ambiguous declaration also masks Any.
               (let ((scope (jai-ts-mode-types--type-scope "Any" namespace)))
                 (not (or (jai-ts-mode-types--instance-p scope)
                          (and (null scope) (jai-ts-mode-types--masked-p "Any" node locals))
                          (jai-ts-mode-types--lookup "Any" scope locals node)))))
          (jai-ts-mode-types--builtin "Any_Struct"))
         (t
          (let* ((parts (jai-ts-mode-types--qualified-parts type))
                 (base (let ((jai-ts-mode-types--implicit-deref
                              (or jai-ts-mode-types--implicit-deref (consp (cdr parts)))))
                         (jai-ts-mode-types--resolve-head (or (car parts) type) namespace locals
                                                          (if parts 0 indices) call node)))
                 (tail (cdr parts)))
            (while (and base tail)
              (pcase-let* ((`(,name . ,args) (pop tail))
                           (jai-ts-mode-types--implicit-deref
                            (or jai-ts-mode-types--implicit-deref (consp tail)))
                           (target (jai-ts-mode-types--qualified (list name) nil locals base)))
                ;; Only the final bare type can be an open procedure parameter.
                (setq base (and target (jai-ts-mode-types--specialize
                                        (car target) (cdr target) (if tail 0 indices) args
                                        namespace locals call (unless (and tail (null args)) node))))))
            base)))))))

(defun jai-ts-mode-types--resolve-head (type namespace locals indices call node)
  "Resolve TYPE up to and including its first application."
  (pcase (jai-ts-mode-types--type-head type namespace)
    (`(,_ ,names ,args ,scope ,actual)
     (let ((arg (and call (cdr names)
                     (jai-ts-mode-call-receiver (car call) (nth 1 call) (car names)))))
       (if (and actual (null (cdr names)))
           (unless args (jai-ts-mode-types--actual scope (cdr actual) indices))
         (when-let* ((target
                      (if (or arg actual)
                          (when-let* ((jai-ts-mode-types--implicit-deref t)
                                      (base
                                       (cond ((eq arg :unresolved) nil)
                                             (arg (jai-ts-mode-types--argument
                                                   arg (nth 2 call) (nth 3 call) (nth 1 call)))
                                             (t (jai-ts-mode-types--actual scope (cdr actual) 0)))))
                            (jai-ts-mode-types--qualified (cdr names) nil locals base))
                        (jai-ts-mode-types--qualified names scope locals nil node))))
           (jai-ts-mode-types--specialize (car target) (cdr target) indices args
                                          namespace locals call node)))))))

(defun jai-ts-mode-types--iterator (node locals)
  "Return the sequence of a named or implicit element binding at NODE."
  (when (equal (treesit-node-type node) "identifier")
    (let* ((name (jai-ts-mode--identifier node))
           (binding (assoc name locals))
           (decl (and (cdr binding) (treesit-node-parent (cdr binding))))
           (loop
            (cond
             ((and decl (equal (treesit-node-type decl) "iterator_binding")
                   (treesit-node-eq (cdr binding) (jai-ts-mode-index-child decl "identifier")))
              (treesit-node-parent decl))
             ((and binding (null (cdr binding)) (equal name "it"))
              (treesit-parent-until
               node (lambda (n)
                      (and (equal (treesit-node-type n) "for_statement")
                           (not (jai-ts-mode-index-child n "iterator_binding"))
                           (when-let* ((body (treesit-node-child-by-field-name n "body")))
                             (<= (treesit-node-start body) (treesit-node-start node))))))))))
      (and loop (treesit-node-child-by-field-name loop "iterator")))))

(defvar jai-ts-mode-types--arguments nil
  "Results of generic argument inference shared by nested calls in one request.")

(defun jai-ts-mode-types--pattern-slot (instance name others)
  "Find NAME in a struct pattern of distinct type variables not bound by OTHERS."
  (let ((variable (concat "$" name)) seen slot)
    (catch 'invalid
      (pcase-dolist (`(,key . ,arg) (jai-ts-mode-types--instance-bindings instance))
        (unless (and (stringp arg) (string-match-p (rx bos "$" (+ (any alnum "_")) eos) arg)
                     (not (member arg seen))
                     (not (and others (jai-ts-mode-call--binding others (substring arg 1)))))
          (throw 'invalid nil))
        (push arg seen)
        (when (equal arg variable) (setq slot key)))
      slot)))

(defun jai-ts-mode-types--struct-argument (pattern indices locals call &optional nominal)
  "Resolve a type variable in a direct struct PATTERN such as Box($T).
Require the same declaration and pointer depth on both sides.  Only
distinct type variables are supported, never constraints or value slots."
  (pcase-let ((`(,entry ,param ,name ,value) pattern))
    (when-let* (((equal (treesit-node-type call) "call_expression"))
                ;; Navigation can retain a sole declaration even when the
                ;; call is invalid.  Do not infer a result from it.
                ((not (treesit-node-check call 'has-error)))
                (params (jai-ts-mode-entry-parameters entry))
                (pairs (jai-ts-mode-call--match params (jai-ts-mode-call--arguments call)))
                ((jai-ts-mode-call--viable-p params pairs locals t))
                (view (jai-ts-mode-types--call-view call locals))
                (formal (jai-ts-mode-types--signature-nominal entry (jai-ts-mode-param-pattern param) view 'instance))
                (template (nth 3 formal))
                (slot (jai-ts-mode-types--pattern-slot template name (remq param params)))
                (actual (jai-ts-mode-types--operand value locals 'instance))
                (instance (nth 3 actual))
                ((equal (butlast formal) (butlast actual)))
                (binding (assoc slot (jai-ts-mode-types--instance-bindings instance))))
      (if nominal (jai-ts-mode-types--nominal-binding instance (cdr binding) t)
        (jai-ts-mode-types--actual instance (cdr binding) indices)))))

(defun jai-ts-mode-types--argument (binding locals depth node)
  "Infer BINDING once per subscript count and remaining recursion depth.
Bound the number of distinct branches even if every overload differs."
  (let ((arg (car binding)) (indices (cdr binding)))
    (if (stringp arg)
        (jai-ts-mode-types--resolve arg nil locals indices nil node)
      (let* ((jai-ts-mode-types--arguments (or jai-ts-mode-types--arguments
                                               (make-hash-table :test #'equal)))
             ;; A struct pattern's result also depends on which formal
             ;; matched and which of its type arguments the result uses.
             (key (if (consp arg)
                      (list 'struct (jai-ts-mode-entry-file (car arg))
                            (jai-ts-mode-entry-pos (car arg)) (nth 2 arg)
                            (treesit-node-start node) indices depth)
                    (list (treesit-node-start arg) (treesit-node-end arg) indices depth)))
             (cached (gethash key jai-ts-mode-types--arguments 'unknown)))
        (cond ((not (eq cached 'unknown)) cached)
              ((< (hash-table-count jai-ts-mode-types--arguments) 128)
               (puthash key (if (consp arg)
                                (jai-ts-mode-types--struct-argument arg indices locals node)
                              (jai-ts-mode-types--expression arg locals indices (1+ depth)))
                        jai-ts-mode-types--arguments)))))))

(require 'jai-ts-mode-using)

(defun jai-ts-mode-types--enclosing-parameter (name node)
  "Resolve NAME in a struct header or nested body, respecting inner aliases."
  (let ((owner node) inner id)
    (while (and (not id)
                (setq owner (jai-ts-mode--ancestor owner "struct_declaration")))
      (when-let* ((params (jai-ts-mode-index-child owner "named_parameters")))
        (setq id (cl-loop for param in (treesit-node-children params t)
                          for candidate = (treesit-node-child-by-field-name param "name")
                          when (equal name (jai-ts-mode--identifier candidate)) return candidate)))
      (unless id (push owner inner)))
    (when id
      ;; Check intervening blocks only after a parameter actually matched.
      (or (cl-loop for struct in (nreverse inner)
                   for block = (jai-ts-mode-index-child struct "block")
                   when block thereis (jai-ts-mode-local-overloads block name t))
          (list (jai-ts-mode-index--entry (treesit-node-parent id) id buffer-file-name 'member))))))

(defun jai-ts-mode-types--select (name node locals &optional shared)
  "Return (ENTRIES . NAMESPACE) for unqualified NAME at NODE.
Check locals, promotions and enclosing parameters before SHARED or the index."
  (if (assoc name locals)
      (list (jai-ts-mode-types--lookup name nil locals))
    (or (jai-ts-mode-using-selection name node)
        (list (or (and node (not (jai-ts-mode-declaration-name-p node))
                       (jai-ts-mode-types--enclosing-parameter name node))
                  (jai-ts-mode-types--lookup name nil nil node shared))))))

(defun jai-ts-mode-types--selection (expr locals depth &optional shared)
  "Select EXPR's declarations and their namespace, without filtering calls."
  (let ((jai-ts-mode-types--implicit-deref t))
    (pcase (treesit-node-type expr)
      ("identifier" (jai-ts-mode-types--select (jai-ts-mode--identifier expr) expr locals shared))
      ((or "member_expression" "member_type")
       (jai-ts-mode-types--select-member
        expr (jai-ts-mode-types--expression (jai-ts-mode-types--receiver-node expr)
                                            locals 0 (1+ depth)))))))

(defun jai-ts-mode-types--callee (call locals &optional shared)
  "Return (ENTRIES . NAMESPACE) for CALL before overload selection."
  (if (equal (treesit-node-type call) "parameterized_type")
      (when-let* ((head (treesit-node-child call 0 t))
                  (selected (jai-ts-mode-types--selection head locals 0))
                  ((length= (car selected) 1))
                  ((equal (jai-ts-mode-entry-kind (caar selected)) "struct_declaration")))
        selected)
    (jai-ts-mode-types--selection (treesit-node-child-by-field-name call "function")
                                  locals 0 shared)))

(defun jai-ts-mode-types-call (call locals &optional partial shared)
  "Return hydrated declarations for CALL in LOCALS, optionally using SHARED.
PARTIAL retains signatures with required arguments still to enter."
  (let ((selected (jai-ts-mode-types--callee call locals shared)))
    (jai-ts-mode-call-filter (car selected) call locals (not partial) selected)))

(defun jai-ts-mode-types--result (entry namespace node locals indices depth slot)
  "Resolve one call or read operator result in its declaring scope."
  (let* ((result (nth (or slot 0) (jai-ts-mode-entry-returns entry)))
         (generic (jai-ts-mode-call-generic entry node result indices)))
    (cond
     ((equal (jai-ts-mode-entry-kind entry) "struct_declaration")
      (jai-ts-mode-types--resolve (treesit-node-text node t) nil locals indices nil node))
     (generic (jai-ts-mode-types--generic-value generic result indices locals depth node))
     (t (jai-ts-mode-types--resolve
         result (jai-ts-mode-types--origin entry namespace)
         (jai-ts-mode-types--locals entry) indices
         (and result (string-match-p (rx (any ".([")) result) (list entry node locals depth))
         (jai-ts-mode-types--local-node entry))))))

(defun jai-ts-mode-types--read-result (entry source actual kind node locals indices depth)
  "Return a singleton result for a possible subscript overload, nil for a mismatch.
An unknown candidate contributes (nil), preventing a speculative fallback."
  (let* ((params (jai-ts-mode-entry-parameters entry))
         (pointer (equal (jai-ts-mode-entry-name entry) "operator *[]"))
         (returns (jai-ts-mode-entry-returns entry)))
    (when (and (length= params 2) (jai-ts-mode-call--compatible kind (jai-ts-mode-param-pattern (cadr params))))
      (let ((formal (jai-ts-mode-types--formal entry (car params) source))
            (root (jai-ts-mode-index-module-of entry source)))
        ;; *[] can implicitly take the address of the container.
        (when (and pointer (eq 1 (car formal)))
          (setq actual (cons 1 (cdr actual))))
        (pcase (jai-ts-mode-types--nominal-match actual formal)
          (:unknown '(nil))
          ('t
           (list (and (length= returns 1) (car returns)
                     (or (not pointer) (string-prefix-p "*" (car returns)))
                     (jai-ts-mode-types--result
                      entry (and root (cons 'module root)) node locals
                      (if pointer (1+ indices) indices) depth nil)))))))))

(defun jai-ts-mode-types--index-read (node locals indices depth)
  "Follow declared [] and *[] reads on a known struct operand.
Never use the assignment operator or guess from a unique operator name."
  (let* ((jai-ts-mode-types--overload-views (make-hash-table :test #'equal))
         (object (treesit-node-child-by-field-name node "object"))
         (index (treesit-node-child-by-field-name node "index")))
    (when-let* ((object) (index) ((not (treesit-node-check node 'has-error)))
                (actual (jai-ts-mode-types--operand object locals))
                ((zerop (car actual))))
      (let ((kind (jai-ts-mode-call--known-type index locals))
            (sources (jai-ts-mode-index-operator-views node (jai-ts-mode-types--view nil)))
            (jai-ts-mode-types--arguments (or jai-ts-mode-types--arguments
                                              (make-hash-table :test #'equal))))
        ;; Prefer [] even if *[] returns a different type.  A stale or
        ;; ambiguous [] must not be mistaken for the absence of a match.
        (catch 'resolved
          (dolist (name jai-ts-mode-index-read-operators)
            (let (seen results)
              (dolist (source sources)
                (let ((entries (jai-ts-mode-index-get name source)))
                  (when (and entries (not (jai-ts-mode-index-hydrate-entries entries t)))
                    (throw 'resolved nil))
                  (dolist (entry entries)
                    (unless (memq entry seen)
                      (push entry seen)
                      (setq results
                            (append (jai-ts-mode-types--read-result
                                     entry source actual kind node locals indices depth)
                                    results))))))
              (when results
                (throw 'resolved (jai-ts-mode-types--consensus (delete-dups results)))))))))))

(defun jai-ts-mode-types--expression (node locals indices depth &optional slot)
  "Return (MEMBERS . NAMESPACE) for NODE, bounding initializer recursion."
  (when (and node (< depth 24))
    (let ((jai-ts-mode-types--memo (or jai-ts-mode-types--memo
                                       (make-hash-table :test #'equal)))
          (jai-ts-mode-types--views (or jai-ts-mode-types--views
                                        (make-hash-table :test #'equal))))
      (cl-labels
        ((recur (expr &optional subscripts)
           (jai-ts-mode-types--expression expr locals (or subscripts indices) (1+ depth)))
         (field (expr key) (treesit-node-child-by-field-name expr key))
         (select (expr) (jai-ts-mode-types--selection expr locals depth)))
      (pcase (treesit-node-type node)
        ("parenthesized_expression"
         (jai-ts-mode-types--expression (jai-ts-mode-types--inner node) locals indices (1+ depth) slot))
        ("string" (when (zerop indices) (jai-ts-mode-types--builtin "Newstring")))
        ("index_expression"
         (or (recur (field node "object") (1+ indices))
             (jai-ts-mode-types--index-read node locals indices depth)))
        ("unary_expression"
         (pcase (treesit-node-text (field node "operator") t)
           ("<<" (recur (field node "operand") (1+ indices)))
           ("*" (when (or jai-ts-mode-types--implicit-deref (> indices 0))
                  (recur (field node "operand") (max 0 (1- indices)))))))
        ((and "member_expression" (guard (jai-ts-mode-index-child node "postfix_dereference")))
         (recur (field node "object") (1+ indices)))
        ((or "array_type" "pointer_type" "parameterized_type" "member_type")
         (jai-ts-mode-types--resolve (treesit-node-text node t) nil locals indices nil node))
        ("array_literal"
         (jai-ts-mode-types--resolve (jai-ts-mode-index-array-literal-type node)
                                     nil locals indices nil node))
        ((or "cast_expression" "struct_literal")
         (jai-ts-mode-types--resolve (treesit-node-text (field node "type") t) nil locals indices nil node))
        ("call_expression"
         (let* ((fn (field node "function"))
                (selected (select fn))
                (jai-ts-mode-types--arguments (or jai-ts-mode-types--arguments
                                                  (make-hash-table :test #'equal)))
                ;; Compare resolved declarations, since two files can use
                ;; the same spelling for different private return types.
                (types (delete-dups
                        (cl-loop for e in (jai-ts-mode-call-filter (car selected) node locals t selected)
                                 ;; A void overload cannot provide a receiver.
                                 ;; A callback alias has an unknown return and
                                 ;; must prevent inference from one branch.
                                 when (or (jai-ts-mode-entry-result e)
                                          (not (equal (jai-ts-mode-entry-kind e) "procedure_declaration")))
                                 collect (jai-ts-mode-types--result
                                          e (cdr selected) node locals indices depth slot)))))
           (if (and (not (car selected)) (<= indices 1) (zerop (or slot 0))
                    (equal (treesit-node-type fn) "identifier")
                    (equal (jai-ts-mode--identifier fn) "type_info"))
               (jai-ts-mode-types--type-info node locals #'select)
             (jai-ts-mode-types--consensus types))))
        ((or "identifier" "member_expression")
         (if-let* ((iter (jai-ts-mode-types--iterator node locals)))
             (let ((pointer (seq-some (lambda (n) (equal (treesit-node-type n) "*"))
                                      (treesit-node-children (treesit-node-parent iter)))))
               (jai-ts-mode-types--expression
                iter (jai-ts-mode-visible-locals iter (treesit-node-start iter))
                (if pointer (max 1 indices) (1+ indices)) (1+ depth)))
           (pcase-let* ((`(,entries . ,ns) (select node))
                        (entry (and (length= entries 1) (car entries)))
                        (array (and entry (equal (jai-ts-mode-entry-name entry) "data")
                                    (jai-ts-mode-types--origin entry ns))))
             (if (not entry)
                 (when (and (null entries) (zerop indices) (equal (treesit-node-type node) "identifier"))
                   (jai-ts-mode-types--builtin-value node locals))
               (cond
                ((and (jai-ts-mode-types--instance-p array)
                      (jai-ts-mode-types--instance-element array))
                 (jai-ts-mode-types--data array (max 0 (1- indices))))
                ((jai-ts-mode-types--type-parameter-p entry)
                 (jai-ts-mode-types--specialize entry ns indices))
                ((and (equal (jai-ts-mode-entry-kind entry) "import") (zerop indices))
                 (when-let* ((target (jai-ts-mode-index-target entry))
                             (module (cons 'module target))
                             (table (jai-ts-mode-index-visible module)))
                   (puthash module table jai-ts-mode-types--views)
                   (cons (apply #'append (hash-table-values table)) module)))
                ((and (not (member (jai-ts-mode-entry-kind entry)
                                   '("struct_declaration" "enum_declaration" "procedure_declaration")))
                      (jai-ts-mode-types--declared-type entry))
                 (or (and (zerop indices) (jai-ts-mode-types-inline entry ns))
                     (jai-ts-mode-types--resolve (jai-ts-mode-entry-type entry)
                                                 (jai-ts-mode-types--origin entry ns)
                                                 (jai-ts-mode-types--locals entry)
                                                 indices nil
                                                 (jai-ts-mode-types--local-node entry))))
                ((and (eq (jai-ts-mode-entry-scope entry) 'local)
                      (equal (jai-ts-mode-entry-kind entry) "variable_declaration"))
                 (jai-ts-mode-types--initializer (cdr (assoc (jai-ts-mode-entry-name entry) locals))
                                                 indices depth node))
                ((zerop indices) (jai-ts-mode-types--specialize entry ns indices))))))))))))

(defun jai-ts-mode-types-at-dot (dot locals)
  "Find the complete receiver ending before DOT, even during error recovery."
  (let* ((end (save-excursion (goto-char dot) (skip-chars-backward " \t\n") (point)))
         (node (treesit-node-at (max (point-min) (1- end)) 'jai))
         receiver)
    (while (and node (= end (treesit-node-end node)))
      (when (member (treesit-node-type node)
                    '("identifier" "string" "member_type" "parameterized_type"
                      "member_expression" "index_expression" "call_expression"
                      "parenthesized_expression" "cast_expression" "struct_literal" "array_literal"))
        (setq receiver node))
      (setq node (treesit-node-parent node)))
    (jai-ts-mode-index--table (car (jai-ts-mode-types--expression receiver locals 0 0)))))

(defun jai-ts-mode-types--receiver-node (expr)
  "Return the receiver of a member expression or qualified type EXPR."
  (if (equal (treesit-node-type expr) "member_type")
      (treesit-node-child expr 0 t)
    (treesit-node-child-by-field-name expr "object")))

(defun jai-ts-mode-types-member-entries (id locals)
  "Resolve the explicit receiver of parsed member ID in LOCALS."
  (car (jai-ts-mode-types--expression
        (jai-ts-mode-types--receiver-node (treesit-node-parent id)) locals 0 0)))

(defun jai-ts-mode-types-lookup (name node &optional shared)
  "Resolve NAME at NODE, using SHARED for global reference candidates."
  (cond
   ((and node (jai-ts-mode--overlay-anchor-p node))
    (jai-ts-mode-types--overlay-targets name node))
   ((and node (equal (treesit-node-field-name node) "member"))
    (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e)))
                (jai-ts-mode-types-member-entries
                 node (jai-ts-mode-visible-locals node (treesit-node-start node)))))
   (t (car (jai-ts-mode-types--select name node nil shared)))))

(provide 'jai-ts-mode-types)
;;; jai-ts-mode-types.el ends here
