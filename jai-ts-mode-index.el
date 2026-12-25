;;; jai-ts-mode-index.el --- Source index for Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'treesit)
(require 'jai-ts-mode-scope)
(require 'jai-ts-mode-cache)

(defcustom jai-ts-mode-index-gc-threshold (* 16 1024 1024)
  "Temporary allocation threshold in bytes during source indexing.
Use this threshold even if Emacs normally collects more frequently.
Temporarily disable the percentage floor to bound allocation between
collections on large heaps.  This is not a memory limit.
Nil preserves both GC settings."
  :type '(choice (const :tag "Use Emacs settings" nil) (integer :tag "Bytes"))
  :group 'jai-ts)

(defmacro jai-ts-mode-index-with-gc (&rest body)
  "Run BODY with indexing GC settings, without forcing collection."
  (declare (indent 0) (debug t))
  (let ((threshold (make-symbol "threshold")))
    `(let* ((,threshold (and (integerp jai-ts-mode-index-gc-threshold)
                             (> jai-ts-mode-index-gc-threshold 0)
                             jai-ts-mode-index-gc-threshold))
            (gc-cons-threshold (or ,threshold gc-cons-threshold))
            (gc-cons-percentage (if ,threshold 0.0 gc-cons-percentage)))
       ,@body)))

(defcustom jai-ts-mode-jai-directory nil
  "Jai installation directory containing modules/.
Absolute and ~/ paths refer to the source host, including over TRAMP.
If nil, look for the compiler in PATH and follow symlinks to its bin directory."
  :type '(choice (const :tag "Detect automatically" nil) directory)
  :group 'jai-ts)

(defcustom jai-ts-mode-module-path nil
  "Additional module directories in search order, before project modules.
Relative paths are resolved from the importing file's directory."
  :type '(repeat directory)
  :group 'jai-ts)

(defun jai-ts-mode-index--detect-directory ()
  "Find an installation from a Jai compiler in PATH without executing it."
  (cl-loop with remote = (file-remote-p default-directory)
           for command in '("jai" "jai-macos" "jai-linux" "jai.exe")
           ;; executable-find returns the name local to the remote host.
           for exe = (if remote
                         (when-let* ((path (executable-find command t)))
                           (concat remote path))
                       (executable-find command))
           when exe
           thereis (let ((root (expand-file-name "../" (file-name-directory
                                                        (file-truename exe)))))
                     (and (file-directory-p (expand-file-name "modules" root)) root))))

(defun jai-ts-mode-index-host-path (path dir)
  "Interpret absolute PATH on the host of DIR, rejecting foreign hosts.
Relative names still need to be expanded against the importing directory."
  (if (not (file-name-absolute-p path)) path
    (let ((remote (file-remote-p dir)) (host (file-remote-p path)))
      (cond ((equal remote host) path)
            ((not host) (concat remote path))))))

(defun jai-ts-mode-index-sdk (&optional dir)
  "Return the SDK directory for source directory DIR on its own host."
  (let ((default-directory (or dir (jai-ts-mode-index-directory))))
    (if jai-ts-mode-jai-directory
        (jai-ts-mode-index-host-path jai-ts-mode-jai-directory default-directory)
      (jai-ts-mode-index--detect-directory))))

(defun jai-ts-mode-index-entry ()
  "Return the configured entry expanded on the current source host."
  (when-let* ((path (bound-and-true-p jai-ts-mode-entry-file))
              (entry (jai-ts-mode-index-host-path path (jai-ts-mode-index-directory))))
    (expand-file-name entry)))

(defun jai-ts-mode-source-directive (node)
  "Return (KIND PATH) for a literal source import or load at NODE.
KIND is one of module, dir, file or load.  Ignore string imports,
library directives and arguments passed to parameterized modules."
  (when-let* (((not (treesit-node-check node 'extra)))
              (import (jai-ts-mode--ancestor node "import" t))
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

(defun jai-ts-mode-index-module-dirs (dir)
  "Search project modules before the installed Jai distribution."
  (let ((origin dir) roots)
    (while dir
      (push (expand-file-name "modules" dir) roots)
      (let ((parent (file-name-directory (directory-file-name dir))))
        (setq dir (unless (equal dir parent) parent))))
    (delete-dups
     (append (cl-loop for path in jai-ts-mode-module-path
                      for source = (jai-ts-mode-index-host-path path origin)
                      when source collect (expand-file-name source origin))
             (nreverse roots)
             (when-let* ((root (jai-ts-mode-index-sdk origin)))
               (list (expand-file-name "modules" root)))))))

(defvar jai-ts-mode-index--observed nil
  "When building an application, record versions of imported files here.")
(defvar jai-ts-mode-index--imported nil
  "When building an application, record files reached via #import.")
(defvar jai-ts-mode-index--directories nil
  "Directory truename cache shared across one traversal.")
(defvar jai-ts-mode-index--module-dirs-cache nil
  "Module search directory cache shared across one traversal.")

(defun jai-ts-mode-index-same-host-p (file origin)
  "Allow source lookups only on the host of ORIGIN, including local files."
  (equal (file-remote-p file) (file-remote-p origin)))

(defun jai-ts-mode-index--readable-p (file)
  ;; TRAMP can answer the existence check inside `file-regular-p' from
  ;; cached attributes.  Asking in the other order costs a round trip.
  (and (or (not (file-remote-p file)) (file-attributes file))
       (file-regular-p file) (file-readable-p file)))

(defun jai-ts-mode-index-resolve (spec dir)
  "Resolve a source directive SPEC relative to DIR without running Jai."
  (pcase-let* ((`(,kind ,path) spec)
               (path (subst-char-in-string ?\\ ?/ path))
               (path (jai-ts-mode-index-host-path path dir))
               (base (and path (expand-file-name path dir)))
               (files
                (pcase (and base kind)
                  ('nil nil)
                  ('module
                   (let ((dirs (if jai-ts-mode-index--module-dirs-cache
                                   (or (gethash dir jai-ts-mode-index--module-dirs-cache)
                                       (puthash dir (jai-ts-mode-index-module-dirs dir)
                                                jai-ts-mode-index--module-dirs-cache))
                                 (jai-ts-mode-index-module-dirs dir))))
                     (cl-loop for root in dirs
                              for prefix = (expand-file-name path root)
                              append (list (concat prefix ".jai")
                                           (expand-file-name "module.jai" prefix)))))
                  ('dir (list (expand-file-name "module.jai" base)))
                  (_ (list base)))))
    (seq-find (lambda (file)
                (when (jai-ts-mode-index-same-host-p file dir)
                  (let ((file-name-handler-alist (and (file-remote-p file) file-name-handler-alist)))
                    (or (jai-ts-mode-index--readable-p file)
                        ;; A new local module can supersede a fallback.
                        (when jai-ts-mode-index--observed
                          (puthash file :missing jai-ts-mode-index--observed)
                          nil)))))
              files)))

(defcustom jai-ts-mode-entry-file nil
  "Optional application entry file for reverse #load lookup.
Use an absolute path on the source host for custom build layouts."
  :type '(choice (const :tag "Discover automatically" nil) file)
  :group 'jai-ts)

(defvar jai-ts-mode-index--source-version nil
  "Version shared by all declarations and fields from a single source scan.")

(cl-defstruct (jai-ts-mode-entry (:constructor jai-ts-mode-entry-create))
  name kind file pos line column summary scope spec using parameters result returns doc type module display
  (members :unknown) (version jai-ts-mode-index--source-version) alias-p)

(defun jai-ts-mode-index-branch (entry)
  "Return the source interval of ENTRY's conditional member scope, if any."
  (let ((scope (jai-ts-mode-entry-scope entry)))
    (when (eq (car-safe scope) 'conditional-member) (cdr scope))))

(defvar jai-ts-mode-index--files (make-hash-table :test #'equal))
(defvar jai-ts-mode-index--edges (make-hash-table :test #'equal))

(defun jai-ts-mode-index-directory ()
  (if buffer-file-name (file-name-directory buffer-file-name) default-directory))

(defun jai-ts-mode-index-target (entry)
  "Resolve a source dependency relative to the declaring file."
  (when-let* ((spec (jai-ts-mode-entry-spec entry)))
    (jai-ts-mode-index-resolve
     spec (or (and (jai-ts-mode-entry-file entry)
                   (file-name-directory (jai-ts-mode-entry-file entry)))
              default-directory))))

(defun jai-ts-mode-index-child (node kind)
  "Return the first direct named child of NODE with type KIND."
  (when node
    (let ((count (treesit-node-child-count node t))
          (i 0) found)
      (while (and (< i count) (not found))
        (let ((child (treesit-node-child node i t)))
          (if (equal (treesit-node-type child) kind)
              (setq found child)
            (setq i (1+ i)))))
      found)))

(defun jai-ts-mode-index--doc (node)
  "Collect contiguous comment lines immediately before NODE."
  (save-excursion
    (goto-char (treesit-node-start node))
    (let (lines prev)
      (while (and (setq prev (treesit-node-prev-sibling node t))
                  (member (treesit-node-type prev) '("comment" "block_comment"))
                  (string-match-p "\\`[ \t]*\n[ \t]*\\'"
                                  (buffer-substring-no-properties (treesit-node-end prev) (point)))
                  (progn (goto-char (treesit-node-start prev))
                         (string-match-p "\\`[ \t]*\\'"
                                         (buffer-substring-no-properties
                                          (line-beginning-position) (point)))))
        (let ((text (treesit-node-text prev t)))
          (push (string-trim (if (string-prefix-p "/*" text)
                                 (substring text 2 -2)
                               (string-trim-left text "/+"))) lines))
        (setq node prev))
      (when lines (string-join lines "\n")))))

(defun jai-ts-mode-index-type-argument (node)
  "Return the type spelling at NODE, without evaluating it as a value."
  (while (equal (treesit-node-type node) "parenthesized_expression")
    (setq node (seq-find (lambda (n) (not (treesit-node-check n 'extra)))
                         (treesit-node-children node t))))
  (when (equal (treesit-node-type node) "directive_type")
    (setq node (jai-ts-mode-index-child node "types")))
  (treesit-node-text node t))

(defun jai-ts-mode-index--parameter-default (param type)
  "Read a direct default on PARAM of TYPE without evaluating it.
Keep only a presence flag for values.  An equals sign in a comment or
a callback's parameter list does not make the outer argument optional."
  (unless (treesit-node-check param 'has-error)
    (when-let* ((op (seq-find (lambda (n) (equal (treesit-node-type n) "="))
                              (treesit-node-children param))))
      (let ((value (treesit-node-next-sibling op t)))
        (while (and value (treesit-node-check value 'extra))
          (setq value (treesit-node-next-sibling value t)))
        (when (and value (not (treesit-node-check value 'missing)))
          (if (equal type "Type") (jai-ts-mode-index-type-argument value) t))))))

(defun jai-ts-mode-index--restriction (node &optional pattern)
  "Read a named Jai restriction, retaining pointer and array depth.
For *$T/Box use *Box inside the body and *$T as the caller's PATTERN.
The displayed signature always uses the original source."
  (let ((part node) wrappers)
    (while (equal (treesit-node-type part) "types")
      (setq part (treesit-node-child part 0 t))
      (when (member (treesit-node-type part) '("pointer_type" "array_type"))
        (push (if (equal (treesit-node-type part) "pointer_type") "*" "[]") wrappers)
        (setq part (jai-ts-mode-index-child part "types"))))
    (when-let* (((equal (treesit-node-type part) "polymorphic_type"))
                ((not (treesit-node-check part 'has-error)))
                (bound (jai-ts-mode-index-child part "types"))
                ((not (seq-some (lambda (n) (equal (treesit-node-type n) "interface"))
                                (treesit-node-children part))))
                ((member (treesit-node-type (treesit-node-child bound 0 t))
                         '("identifier" "member_type" "parameterized_type")))
                (name (jai-ts-mode-index-child part "identifier"))
                (text (treesit-node-text bound t))
                ((not (string-search "$" text))))
      (concat (apply #'concat (nreverse wrappers))
              (if pattern (concat "$" (jai-ts-mode--identifier name)) text)))))

;; Keep parameter records compact and usable with assoc.  Matching relies
;; on object identity, and absent optional tail slots read as nil.
(defsubst jai-ts-mode-param-name (param) (car param))
(defsubst jai-ts-mode-param-text (param) (cadr param))
(defsubst jai-ts-mode-param-variadic-p (param) (nth 2 param))
(defsubst jai-ts-mode-param-pattern (param) (nth 3 param))
(defsubst jai-ts-mode-param-offset (param) (nth 4 param))
(defsubst jai-ts-mode-param-default (param)
  "Return PARAM's struct type default, t for other defaults, or nil."
  (nth 5 param))
(defsubst jai-ts-mode-param-bound (param) (nth 6 param))
(defsubst jai-ts-mode-param-formal (param)
  "Use PARAM's restriction for overload comparison, preserving its pattern."
  (or (jai-ts-mode-param-bound param) (jai-ts-mode-param-pattern param)))

(defun jai-ts-mode-index--parameters (proc start)
  "Return (NAME TEXT VARIADIC TYPE OFFSET [DEFAULT BOUND]).
OFFSET is relative to START.  Retain a procedure's named restriction
separately from its generic pattern for matching read operators."
  (when-let* ((params (jai-ts-mode-index-child proc "named_parameters")))
    (cl-loop with struct = (equal (treesit-node-type proc) "struct_declaration")
             for param in (treesit-node-children params t)
             when (equal (treesit-node-type param) "parameter")
             collect (let* ((type (treesit-node-child-by-field-name param "type"))
                            (text (treesit-node-text type t))
                            (id (treesit-node-child-by-field-name param "name"))
                            (display (treesit-node-text param t))
                            (default (and (string-search "=" display)
                                          (jai-ts-mode-index--parameter-default param (and struct text))))
                            (bound (and (not struct) text (string-search "/" text)
                                        (jai-ts-mode-index--restriction type))))
                       (cl-list* (jai-ts-mode--identifier id)
                                 display
                                 (and (jai-ts-mode-index-child type "varargs_type") t)
                                 (if bound (jai-ts-mode-index--restriction type t) text)
                                 (and id (- (treesit-node-start id) start))
                                 (cond (bound (list default bound)) (default (list default))))))))

(defvar jai-ts-mode-index--line nil)
(defvar jai-ts-mode-index--summary nil
  "Summary text for the current source line during an ordered scan.")

(defun jai-ts-mode-index--line-number ()
  "Count newlines incrementally during a source-order scan."
  (if (not jai-ts-mode-index--line) (line-number-at-pos)
    (let ((bol (line-beginning-position)))
      (when (< bol (car jai-ts-mode-index--line))
        (setq jai-ts-mode-index--line (cons (point-min) 1)))
      (cl-incf (cdr jai-ts-mode-index--line) (count-lines (car jai-ts-mode-index--line) bol))
      (setcar jai-ts-mode-index--line bol)
      (cdr jai-ts-mode-index--line))))

(defun jai-ts-mode-index--initializer (node id)
  "Find the initializer corresponding to ID in a multi-name declaration."
  (let ((first (treesit-node-child-by-field-name node "value")))
    (when first
      (if (or (not id) (treesit-node-eq id (treesit-node-child-by-field-name node "name"))) first
        (let* ((children (treesit-node-children node t))
               (names (seq-filter #'jai-ts-mode-declaration-name-p children))
               (values (seq-filter (lambda (n) (equal (treesit-node-field-name n) "value")) children)))
          (nth (or (seq-position names id #'treesit-node-eq) 0) values))))))

(defun jai-ts-mode-index-array-literal-type (literal)
  "Return a view type for LITERAL with an explicit element type.
Its length is immaterial for member and element lookup."
  (when-let* ((element (treesit-node-child-by-field-name literal "type"))
              ((not (treesit-node-check literal 'has-error))))
    (concat "[]" (treesit-node-text element t))))

(defun jai-ts-mode-index--entry-type (node id kind value)
  "Return the declared or inferred type of ID in NODE of KIND.
VALUE is the matching initializer, or :unknown outside a source scan."
  (or (and (equal kind "polymorphic_type") (jai-ts-mode-index--restriction node))
      (when-let* ((annotation (treesit-node-child-by-field-name node "type"))
                  (text (treesit-node-text annotation t)))
        ;; A Type constant can itself name another type.  A typed value
        ;; such as RED : Color : .Red gets its type from the annotation.
        (unless (and (equal kind "const_declaration") (equal text "Type"))
          (or (and (equal kind "parameter") (string-search "/" text)
                   (jai-ts-mode-index--restriction annotation))
              text)))
      (let ((v (if (eq value :unknown) (jai-ts-mode-index--initializer node id) value)))
        (or (when (equal kind "const_declaration")
              (pcase (treesit-node-type v)
                ((or "identifier" "member_expression" "unary_expression")
                 (treesit-node-text v t))
                ;; Alias :: Bucket(T, N).  Keep small applications only.
                ;; The resolver checks that the callee is a struct.
                ("call_expression"
                 (when (and (<= (- (treesit-node-end v) (treesit-node-start v)) 1024)
                            (member (treesit-node-type (treesit-node-child-by-field-name v "function"))
                                    '("identifier" "member_expression")))
                   (treesit-node-text v t)))
                ("directive_type" (treesit-node-text (jai-ts-mode-index-child v "types") t))
                (_ (treesit-node-text (treesit-node-child-by-field-name node "type") t))))
            (pcase (treesit-node-type v)
              ("array_literal" (jai-ts-mode-index-array-literal-type v))
              ((or "struct_literal" "cast_expression")
               (treesit-node-text (treesit-node-child-by-field-name v "type") t)))))))

(defun jai-ts-mode-index--callback (node)
  "Return a direct procedure type on NODE, including #type annotations."
  (let* ((type (treesit-node-child-by-field-name node "type"))
         (directive (jai-ts-mode-index-child type "directive_type"))
         (inner (if directive (jai-ts-mode-index-child directive "types") type)))
    (jai-ts-mode-index-child (jai-ts-mode-index-child inner "procedure_type") "procedure")))

(cl-defun jai-ts-mode-index--populate-entry (entry node id &optional (value :unknown))
  "Fill detail fields of ENTRY from AST NODE and optional identifier ID."
  (save-excursion
    (goto-char (treesit-node-start (or id node)))
    (let* ((kind (treesit-node-type node))
           (proc (and (equal kind "procedure_declaration")
                      (jai-ts-mode-index-child node "procedure")))
           (result (and proc (treesit-node-child-by-field-name proc "result")))
           (bol (line-beginning-position))
           (eol (line-end-position))
           (summary (cond
                     ((and id (> (treesit-node-end id) eol))
                      (jai-ts-mode--source-line (treesit-node-end id)))
                     ((not jai-ts-mode-index--line) (buffer-substring-no-properties bol eol))
                     (t
                      (when (or (not jai-ts-mode-index--summary)
                                (/= bol (car jai-ts-mode-index--line)))
                        (setq jai-ts-mode-index--summary (buffer-substring-no-properties bol eol)))
                      jai-ts-mode-index--summary)))
           (line (jai-ts-mode-index--line-number))
           (column (- (point) bol))
           (display (when (and id (not proc))
                      (let* ((start (treesit-node-start node))
                             (end (min (treesit-node-end node) eol (+ 240 start))))
                        (string-trim (if (and (= bol start) (= end eol)) summary
                                       (buffer-substring-no-properties start end))))))
           ;; Remember whether a constant can name a type.  A typed value
           ;; can also have a type string, but it cannot serve as an alias.
           (value (if (and (eq value :unknown) (equal kind "const_declaration"))
                      (jai-ts-mode-index--initializer node id) value))
           (type (unless (or proc (equal kind "struct_declaration"))
                   (jai-ts-mode-index--entry-type node id kind value)))
           (alias (and type (equal kind "const_declaration")
                       (not (member (treesit-node-type value)
                                    '("struct_literal" "array_literal" "cast_expression")))
                       (let ((annotation (treesit-node-child-by-field-name node "type")))
                         (or (not annotation) (equal (treesit-node-text annotation t) "Type")))))
           (callback (and type (member kind '("parameter" "variable_declaration"))
                          (string-match-p (rx bos (or "(" "#type")) type)
                          (jai-ts-mode-index--callback node)))
           (parameters (cond ((or proc callback)
                              (jai-ts-mode-index--parameters (or proc callback) (point)))
                             ((equal kind "struct_declaration")
                              (jai-ts-mode-index--parameters node (point)))))
           (returns (when result
                      (cl-loop for part in (treesit-node-children result t)
                               for rtype = (pcase (treesit-node-type part)
                                             ("types" part)
                                             ("named_return"
                                              (treesit-node-child-by-field-name part "type")))
                               ;; An inferred named return still occupies its slot.
                               when (or rtype (equal (treesit-node-type part) "named_return"))
                               collect (and rtype (treesit-node-text rtype t)))))
           ;; A callback's result may span several adjacent result fields.
           (result-text
            (if callback
                (when-let* ((first (treesit-node-child-by-field-name callback "result")))
                  (let* ((modifier (jai-ts-mode-index-child callback "procedure_modifier"))
                         (end (if modifier (treesit-node-start modifier) (treesit-node-end callback))))
                    (string-trim-right (buffer-substring-no-properties (treesit-node-start first) end))))
              (and result (treesit-node-text result t))))
           (doc (jai-ts-mode-index--doc
                 (if (equal kind "variable_declaration")
                     (jai-ts-mode--field-statement node) node))))
      ;; Publish atomically with `line' last so an interrupt never leaves
      ;; a partially hydrated entry marked as complete.
      (let ((inhibit-quit t))
        (setf (jai-ts-mode-entry-column entry) column
              (jai-ts-mode-entry-summary entry) summary
              (jai-ts-mode-entry-display entry) display
              (jai-ts-mode-entry-type entry) type
              (jai-ts-mode-entry-alias-p entry) alias
              (jai-ts-mode-entry-parameters entry) parameters
              (jai-ts-mode-entry-returns entry) returns
              (jai-ts-mode-entry-result entry) result-text
              (jai-ts-mode-entry-doc entry) doc
              (jai-ts-mode-entry-line entry) line))
      entry)))

(defconst jai-ts-mode-index--kinds
  '("procedure_declaration" "struct_declaration" "enum_declaration"
    "const_declaration" "variable_declaration" "import" "parameter")
  "Canonical kind strings shared across declaration records.")

(defun jai-ts-mode-index--intern-kind (kind)
  "Return a shared string for standard declaration KIND."
  (or (car (member kind jai-ts-mode-index--kinds)) kind))

(cl-defun jai-ts-mode-index--entry (node id file scope &optional spec using (value :unknown) light)
  (let* ((target (or id node))
         (entry (jai-ts-mode-entry-create
                 :name (and id (jai-ts-mode--identifier id))
                 :kind (cond (spec "import")
                             ((equal (treesit-node-type node) "mixed_assignment") "variable_declaration")
                             (t (jai-ts-mode-index--intern-kind (treesit-node-type node))))
                 :file file :pos (treesit-node-start target)
                 :line (when light :unknown)
                 :scope scope :spec spec :using using)))
    (if light entry
      (jai-ts-mode-index--populate-entry entry node id value))))

(defun jai-ts-mode-index--fill-entry (entry)
  "Hydrate ENTRY from the current buffer, verifying its node still matches."
  (save-restriction
    (widen)
    (let ((pos (jai-ts-mode-entry-pos entry))
          (name (jai-ts-mode-entry-name entry))
          (kind (jai-ts-mode-entry-kind entry))
          (spec (jai-ts-mode-entry-spec entry)))
      (when (and pos (<= (point-min) pos) (< pos (point-max)))
        (let* ((root (treesit-buffer-root-node 'jai))
               (at (treesit-node-descendant-for-range root pos pos)))
          (cond
           (name
            (let ((decl (and at (treesit-node-parent at))))
              (when (and decl
                         (equal (treesit-node-type at) "identifier")
                         (= (treesit-node-start at) pos)
                         (equal (jai-ts-mode--identifier at) name)
                         (equal (treesit-node-field-name at) "name")
                         (or (equal (treesit-node-type decl) kind)
                             (and (equal kind "import")
                                  (member (treesit-node-type decl)
                                          '("const_declaration" "variable_declaration")))))
                (jai-ts-mode-index--populate-entry entry decl at :unknown))))
           ((eq (car-safe spec) 'using)
            (when (and at
                       (equal (treesit-node-type at) "identifier")
                       (= (treesit-node-start at) pos)
                       (equal (jai-ts-mode--identifier at) (cadr spec))
                       (equal (treesit-node-type (treesit-node-parent at)) "using_statement"))
              (jai-ts-mode-index--populate-entry entry at nil :unknown)))
           (t
            (let ((decl (and at (or (jai-ts-mode--ancestor at "import" t) at))))
              (when (and decl (equal (treesit-node-type decl) kind))
                (jai-ts-mode-index--populate-entry entry decl nil :unknown))))))))))

(defun jai-ts-mode-index--in-buffer (buffer function)
  "Call FUNCTION on BUFFER's full text with a Jai parser.
For other modes, parse a temporary copy without changing BUFFER."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (if (jai-ts-mode--parser)
          (funcall function)
        (with-temp-buffer
          (insert-buffer-substring-no-properties buffer)
          (treesit-parser-create 'jai)
          (funcall function))))))

(defun jai-ts-mode-index--read-source (entry function)
  "Call FUNCTION with a parser for ENTRY's indexed source, if still current."
  (save-match-data
    (let* ((file (jai-ts-mode-entry-file entry))
           (jai-ts-mode-index--source-version (jai-ts-mode-entry-version entry))
           (source (car jai-ts-mode-index--source-version)))
      (condition-case nil
          (when (jai-ts-mode-index--entry-current-p entry)
            (cond
             ((not source) (funcall function)) ; Local or anonymous declaration.
             ((bufferp source) (jai-ts-mode-index--in-buffer source function))
             ((jai-ts-mode-index--readable-p file)
              (with-temp-buffer
                (insert-file-contents file)
                ;; The file may have changed during the read.
                (when (jai-ts-mode-index--entry-current-p entry)
                  (treesit-parser-create 'jai)
                  (funcall function))))))
        (file-error nil)))))

(defun jai-ts-mode-index--hydrate-group (entries)
  "Read details for ENTRIES from the same file and version, once."
  (let ((jai-ts-mode-index--line nil)
        (jai-ts-mode-index--summary nil))
    (jai-ts-mode-index--read-source
     (car entries)
     (lambda ()
       (dolist (entry entries) (jai-ts-mode-index--fill-entry entry))))))

(defun jai-ts-mode-index-hydrate (entry)
  "Return ENTRY with details, or nil if they could not be verified."
  (when (and entry (eq :unknown (jai-ts-mode-entry-line entry)))
    (jai-ts-mode-index--hydrate-group (list entry)))
  (and entry (numberp (jai-ts-mode-entry-line entry)) entry))

(defun jai-ts-mode-index--forwarding-load-p (entry)
  "Return non-nil if ENTRY is the only statement, a standalone #load."
  ;; An empty parameter list or a conditional around the load can leave
  ;; only one index entry.  Confirm the actual source before forwarding.
  (and (eq (car (jai-ts-mode-entry-spec entry)) 'load)
       (jai-ts-mode-index--read-source
        entry
        (lambda ()
          (let* ((root (treesit-buffer-root-node 'jai))
                 (statements (seq-remove (lambda (child) (treesit-node-check child 'extra))
                                         (treesit-node-children root t))))
            (and (not (treesit-node-check root 'has-error))
                 (length= statements 1)
                 (equal (treesit-node-type (car statements)) "expression_statement")
                 (jai-ts-mode-index-child (car statements) "import")
                 t))))))

(defun jai-ts-mode-index--parameter-source (file)
  "Read FILE's declarations, following unambiguous module wrappers.
Some modules consist solely of a single #load of the implementation.
Do not borrow parameters from arbitrary dependencies or reexports."
  (let ((entries (jai-ts-mode-index--file file)) key seen)
    (while (and (length= entries 1)
                (jai-ts-mode-index--forwarding-load-p (car entries))
                (setq file (jai-ts-mode-index-target (car entries)))
                (not (member (setq key (file-truename file)) seen)))
      (push key seen)
      (setq entries (jai-ts-mode-index--file file)))
    entries))

(defun jai-ts-mode-index-import-parameters (import args name)
  "Find NAME passed in the module or program argument list ARGS of IMPORT.
These parameters are private, so the export table cannot resolve them."
  (when-let* ((spec (jai-ts-mode-source-directive import))
              ((memq (car spec) '(module file dir)))
              (file (jai-ts-mode-index-resolve spec (jai-ts-mode-index-directory)))
              (candidates (cl-loop for e in (jai-ts-mode-index--parameter-source file)
                                   when (and (equal name (jai-ts-mode-entry-name e))
                                             (equal (jai-ts-mode-entry-kind e) "parameter"))
                                   collect e))
              (first (jai-ts-mode-index-child import "assignment_parameters")))
    (let ((module-p (treesit-node-eq first args)))
      ;; Inspect the source only on an actual name match.  Don't retain
      ;; parser nodes or add a list number to every indexed declaration.
      (jai-ts-mode-index--read-source
       (car candidates)
       (lambda ()
         (cl-loop for entry in candidates
                  for id = (treesit-node-at (jai-ts-mode-entry-pos entry) 'jai)
                  for params = (treesit-node-parent (treesit-node-parent id))
                  for directive = (treesit-node-parent params)
                  when (and (equal (treesit-node-type directive) "module_parameters_directive")
                            (eq module-p (treesit-node-eq
                                          params (jai-ts-mode-index-child
                                                  directive "named_parameters"))))
                  collect entry))))))

(defun jai-ts-mode-index-hydrate-entries (entries &optional verify)
  "Return hydrated ENTRIES, omitting unavailable details.
With VERIFY, return nil unless the entire set is current and complete.
Dropping stale candidates could make an ambiguous overload look unique."
  (let (pending)
    (dolist (e entries)
      (when (and e (eq :unknown (jai-ts-mode-entry-line e)))
        (push e pending)))
    (when pending
      (if (null (cdr pending))
          (jai-ts-mode-index--hydrate-group pending)
        ;; A scan shares one version object across its entries, including
        ;; export copies.  Never mix entries from different scans of a file.
        (let ((groups (make-hash-table :test #'eq)))
          (dolist (e pending)
            (push e (gethash (jai-ts-mode-entry-version e) groups)))
          (maphash (lambda (_ group) (jai-ts-mode-index--hydrate-group group)) groups))))
    (cond
     (verify
      ;; Consecutive overloads commonly share one source.
      (when (cl-loop with checked = :unchecked
                     for e in entries
                     for version = (and e (jai-ts-mode-entry-version e))
                     always (and e (numberp (jai-ts-mode-entry-line e))
                                 (or (eq checked version)
                                     (progn (setq checked version)
                                            (jai-ts-mode-index--entry-current-p e)))))
        entries))
     (pending (seq-filter (lambda (e) (and e (numberp (jai-ts-mode-entry-line e)))) entries))
     (t entries))))

(defun jai-ts-mode-index-using (node)
  "Return the only/except filter on a using statement or t for all names."
  (or (when-let* ((prefix (jai-ts-mode-index-child node "using_prefix")))
        (cl-loop for n in (treesit-node-children prefix t)
                 unless (treesit-node-check n 'extra)
                 collect (let ((text (if (equal (treesit-node-type n) "identifier")
                                         (jai-ts-mode--identifier n)
                                       (treesit-node-text n t))))
                           (if (and (equal (treesit-node-type n) "string")
                                    (length> text 1) (string-suffix-p "\"" text))
                               (substring text 1 -1)
                             text))))
      t))

(defconst jai-ts-mode-index-read-operators '("operator []" "operator *[]")
  "Canonical index keys for subscript reads, never identifier completions.")

(defun jai-ts-mode-index--context-declaration-p (node)
  "Return non-nil if a leading #add_context directive applies to NODE."
  (cl-loop for i below (treesit-node-child-count node t)
           for child = (treesit-node-child node i t)
           while (or (treesit-node-check child 'extra)
                     (equal (treesit-node-type child) "compiler_directive"))
           thereis (equal (treesit-node-text child t) "#add_context")))

(defun jai-ts-mode-index--scan (file &optional parser light)
  "Collect declarations in source order, retaining no parser nodes.
When LIGHT is non-nil, omit detail fields and hydrate them on demand."
  (save-restriction
    (widen)
    (let ((jai-ts-mode-index--line (unless light (cons (point-min) 1)))
          (context (save-match-data
                     (save-excursion
                       (goto-char (point-min))
                       (search-forward "#add_context" nil t))))
          jai-ts-mode-index--summary entries)
      (cl-labels
          ((walk-children (parent scope using)
             (dotimes (idx (treesit-node-child-count parent t))
               (let ((node (treesit-node-child parent idx t)))
                 (pcase (treesit-node-type node)
                   ("scope_directive"
                    (pcase (treesit-node-text (treesit-node-child node 0 t) t)
                      ("#scope_file" (setq scope 'file))
                      ("#scope_module" (setq scope 'module))
                      ("#scope_export" (setq scope 'export))))
                   ("module_parameters_directive"
                    ;; Both module and program parameters are constants
                    ;; visible to the module's loaded files, never exports.
                    ;; Only visit direct lists, not nested callback parameters.
                    (dolist (params (treesit-node-children node t))
                      (when (equal (treesit-node-type params) "named_parameters")
                        (dolist (param (treesit-node-children params t))
                          (when-let* (((equal (treesit-node-type param) "parameter"))
                                      (id (treesit-node-child-by-field-name param "name"))
                                      ((not (treesit-node-check id 'missing))))
                            (push (jai-ts-mode-index--entry param id file 'module nil nil nil light)
                                  entries))))))
                   ((or "static_if_statement" "static_if_case_statement" "switch_case"
                        "block" "expression_statement")
                    (walk-children node scope using))
                   ;; Context members have a separate receiver.  Skip the
                   ;; whole declaration, including any enclosing using.
                   ((guard (and context (eq (char-after (treesit-node-start node)) ?#)
                                (jai-ts-mode-index--context-declaration-p node))) nil)
                   ("using_statement"
                    (walk-children node scope (jai-ts-mode-index-using node)))
                   ("identifier"
                    (when (and using (equal (treesit-node-type parent) "using_statement"))
                      (push (jai-ts-mode-index--entry node nil file scope
                                                      (list 'using (jai-ts-mode--identifier node))
                                                      using :unknown light)
                            entries)))
                   ("import"
                    (when-let* ((spec (jai-ts-mode-source-directive node)))
                      (push (jai-ts-mode-index--entry node nil file scope spec using :unknown light)
                            entries)))
                   ((or "variable_declaration" "const_declaration")
                    ;; Pair fields once, even for a long multi-name declaration.
                    (let (names values)
                      ;; Asking each node for its field walks earlier siblings.
                      ;; Look up fields by index instead.  Commas in a repeated
                      ;; value field are anonymous children of that field too.
                      (dotimes (i (treesit-node-child-count node))
                        (pcase (treesit-node-field-name-for-child node i)
                          ("name" (push (treesit-node-child node i) names))
                          ("value"
                           (let ((child (treesit-node-child node i)))
                             (when (treesit-node-check child 'named) (push child values))))))
                      (setq values (nreverse values))
                      (dolist (id (nreverse names))
                        (let* ((v (pop values))
                               (spec (and (equal (treesit-node-type v) "import")
                                          (jai-ts-mode-source-directive v))))
                          (when (equal (treesit-node-type id) "identifier")
                            (push (jai-ts-mode-index--entry node id file scope spec using v light)
                                  entries))))))
                   ((or "procedure_declaration" "enum_declaration" "struct_declaration")
                    (let ((id (treesit-node-child-by-field-name node "name")))
                      (pcase (treesit-node-type id)
                        ("identifier"
                         (push (jai-ts-mode-index--entry node id file scope nil using nil light) entries))
                        ("operator_name"
                         ;; Operator names have no identifier to hydrate later.
                         (when-let* ((token (treesit-node-child id -1))
                                     (name (concat "operator " (treesit-node-type token)))
                                     ((member name jai-ts-mode-index-read-operators))
                                     (entry (jai-ts-mode-index--entry node id file scope nil using)))
                           (setf (jai-ts-mode-entry-name entry) name)
                           (push entry entries)))))))))))
        (walk-children (if parser (treesit-parser-root-node parser)
                         (treesit-buffer-root-node 'jai))
                       'export nil))
      (nreverse entries))))

(defvar jai-ts-mode-index--file-hits 0)
(defvar jai-ts-mode-index--file-misses 0)
(defvar jai-ts-mode-index--application-hits 0)
(defvar jai-ts-mode-index--application-misses 0)
(defvar jai-ts-mode-index--snapshot-hits 0)
(defvar jai-ts-mode-index--snapshot-misses 0)

(defvar jai-ts-mode-index--access (make-hash-table :test #'equal))
(defvar jai-ts-mode-index--next-prune 0)

(defvar jai-ts-mode-index--buffers nil
  "Visiting buffers shared during one dependency traversal.")

(defun jai-ts-mode-index--buffer-table ()
  "Index buffers by exact name and visited truename, in buffer order.
Truenames follow symlinks without conflating distinct hard links."
  (let ((names (make-hash-table :test #'equal))
        (targets (make-hash-table :test #'equal)))
    (dolist (buf (nreverse (buffer-list)))
      (when-let* ((file (buffer-file-name buf)))
        (puthash file buf names)
        ;; Abbreviate the lookup key instead of expanding every buffer name.
        (when-let* ((target (buffer-local-value 'buffer-file-truename buf)))
          (push buf (gethash target targets)))))
    (cons names targets)))

(defun jai-ts-mode-index--buffer-stamp ()
  "Identify the buffer text and the top-level parse used for indexing.
Tree-sitter can replace a partial tree without changing the text tick.
Check the root without walking declarations or retaining syntax nodes."
  (cons (buffer-chars-modified-tick)
        (when-let* ((parser (jai-ts-mode--parser)))
          (save-restriction
            (widen)
            (let ((root (treesit-parser-root-node parser)))
              (list (treesit-node-start root) (treesit-node-end root)
                    (treesit-node-child-count root t) (treesit-node-check root 'has-error)))))))

(defun jai-ts-mode-index--buffer-version (file buf)
  "Return BUF's version for FILE unless its visiting path was retargeted.
Keep unsaved text for the exact path even after a symlink change."
  (when buf
    (with-current-buffer buf
      (when (or (null buffer-file-truename)
                (and (buffer-modified-p) (equal file buffer-file-name))
                (equal buffer-file-truename (abbreviate-file-name (file-truename buffer-file-name))))
        (cons buf (jai-ts-mode-index--buffer-stamp))))))

(defun jai-ts-mode-index--alias-version (file target)
  "Return a visited version of TARGET, skipping retargeted aliases."
  (let ((key (abbreviate-file-name target)))
    (if jai-ts-mode-index--buffers
        (cl-loop for buf in (gethash key (cdr jai-ts-mode-index--buffers))
                 thereis (jai-ts-mode-index--buffer-version file buf))
      ;; A standalone hydration check needs only one lookup.
      (cl-loop for buf in (buffer-list)
               thereis (and (equal key (buffer-local-value 'buffer-file-truename buf))
                            (buffer-file-name buf)
                            (jai-ts-mode-index--buffer-version file buf))))))

(defun jai-ts-mode-index--disk-version (file &optional visit-target)
  "Return FILE's disk identity, optionally honoring a visited alias."
  (let* ((file-name-handler-alist
          (if (or (null file-name-handler-alist) (not (file-remote-p file)))
              nil file-name-handler-alist))
         (attrs (file-attributes file))
         (target (and attrs (stringp (file-attribute-type attrs))
                      (file-truename file))))
    (or (when visit-target
          (jai-ts-mode-index--alias-version
           file (or target (jai-ts-mode-index--canonical file jai-ts-mode-index--directories t))))
        (when-let* ((actual (if target (file-attributes target) attrs)))
          (list (file-attribute-modification-time actual)
                (file-attribute-size actual)
                (file-attribute-modes actual)
                (file-attribute-status-change-time actual)
                target)))))

(defun jai-ts-mode-index--version (file &optional now)
  ;; Evict unused files, never an entire active project at a size boundary.
  (let ((now (or now (float-time))))
    (puthash file now jai-ts-mode-index--access)
    (when (and (> (hash-table-count jai-ts-mode-index--access) 512)
               (> now jai-ts-mode-index--next-prune))
      (setq jai-ts-mode-index--next-prune (+ now 60))
      (maphash (lambda (path time)
                 (when (> (- now time) 300)
                   (remhash path jai-ts-mode-index--access)
                   (remhash path jai-ts-mode-index--files)
                   (remhash path jai-ts-mode-index--edges)))
               jai-ts-mode-index--access)))
  ;; Scan buffers temporarily bind buffer-file-name.  Only buffers present
  ;; at the start of the traversal can supply visiting edits.
  (or (jai-ts-mode-index--buffer-version
       file (if jai-ts-mode-index--buffers
                (gethash file (car jai-ts-mode-index--buffers))
              (get-file-buffer file)))
      (jai-ts-mode-index--disk-version file t)))

(defcustom jai-ts-mode-index-fast-scan nil
  "Try a lightweight declaration scanner for unopened Jai files.
By default Tree-sitter indexes every file.  With this experimental
option enabled, simple files can skip parsing.  Unsupported syntax
falls back to Tree-sitter for the entire file.  Affects new scans only."
  :type 'boolean
  :group 'jai-ts)

(defconst jai-ts-mode-index--fast-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (modify-syntax-entry ?_ "w" table)
    ;; Jai includes these in identifiers, even non-breaking spaces that
    ;; `forward-comment' would otherwise skip between tokens.
    (modify-syntax-entry '(#xA0 . #x10FFFF) "w" table)
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23n" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\^m "> b" table)
    table)
  "Minimal Jai syntax table for fast top-level scanning of unopened files.")

(defconst jai-ts-mode-index--fast-keywords
  '("using" "if" "ifx" "for" "while" "defer" "return"
    "break" "continue" "remove" "push_context" "operator" "cast" "xx"
    "struct" "enum" "enum_flags" "union" "case" "else"
    "inline" "no_inline" "true" "false" "null")
  "Keywords that cannot start an identifier declaration.")

(defsubst jai-ts-mode-index--fast-ws ()
  (let ((start (point)))
    (forward-comment (point-max))
    ;; An unfinished block comment can swallow all remaining declarations.
    ;; A line comment at EOF returns t, not an integer nesting depth.
    (when (and (eobp) (< start (point))
               (integerp (nth 4 (parse-partial-sexp start (point)))))
      (throw 'jai-fast-fallback :fallback))))

;; Accept a small subset of complete declarations.  In particular, never
;; search ahead for a semicolon or opening brace: it could belong to the
;; next declaration.  All token readers leave point at the next token.
(defsubst jai-ts-mode-index--fast-take (regexp)
  "Consume REGEXP and trailing whitespace at point if present."
  (when (looking-at regexp)
    (goto-char (match-end 0))
    (jai-ts-mode-index--fast-ws)
    t))

(defsubst jai-ts-mode-index--fast-expect (char)
  (unless (eq (char-after) char) (throw 'jai-fast-fallback :fallback))
  (forward-char)
  (jai-ts-mode-index--fast-ws))

(defun jai-ts-mode-index--fast-id ()
  "Read a simple identifier, rejecting incomplete input even at EOF."
  (unless (looking-at "[A-Za-z_][A-Za-z0-9_]*")
    (throw 'jai-fast-fallback :fallback))
  (let ((name (match-string-no-properties 0)))
    (when (member name jai-ts-mode-index--fast-keywords)
      (throw 'jai-fast-fallback :fallback))
    (goto-char (match-end 0))
    (jai-ts-mode-index--fast-ws)
    name))

(defun jai-ts-mode-index--fast-balanced (open close)
  "Skip a delimited form at point, including comments and strings."
  (unless (eq (char-after) open) (throw 'jai-fast-fallback :fallback))
  (let ((end (scan-sexps (point) 1)))
    (unless (and end (eq (char-before end) close))
      (throw 'jai-fast-fallback :fallback))
    (goto-char end)
    (jai-ts-mode-index--fast-ws)
    end))

(defun jai-ts-mode-index--fast-import ()
  "Read a literal import or load, returning its source spec or nil."
  (let ((loadp (jai-ts-mode-index--fast-take "#load\\_>"))
        mods)
    (unless loadp
      (unless (jai-ts-mode-index--fast-take "#import\\_>")
        (throw 'jai-fast-fallback :fallback))
      (while (jai-ts-mode-index--fast-take ",")
        (push (jai-ts-mode-index--fast-id) mods)))
    (let* ((start (point))
           (end (jai-ts-mode-index--fast-balanced ?\" ?\"))
           (path (buffer-substring-no-properties (1+ start) (1- end))))
      (when (string-empty-p path) (throw 'jai-fast-fallback :fallback))
      (unless loadp
        (dotimes (_ 2)
          (when (eq (char-after) ?\()
            (jai-ts-mode-index--fast-balanced ?\( ?\)))))
      (jai-ts-mode-index--fast-expect ?\;)
      (cond (loadp (list 'load path))
            ((member "string" mods) nil)
            ((member "file" mods) (list 'file path))
            ((member "dir" mods) (list 'dir path))
            (t (list 'module path))))))

(defun jai-ts-mode-index--fast-using ()
  "Read an optional using prefix and its filter."
  (when (jai-ts-mode-index--fast-take "using\\_>")
    (if (not (jai-ts-mode-index--fast-take ",")) t
      (let ((mode (jai-ts-mode-index--fast-id)) items)
        (unless (member mode '("only" "except"))
          (throw 'jai-fast-fallback :fallback))
        (jai-ts-mode-index--fast-expect ?\()
        (push (jai-ts-mode-index--fast-id) items)
        (while (jai-ts-mode-index--fast-take ",")
          (push (jai-ts-mode-index--fast-id) items))
        (jai-ts-mode-index--fast-expect ?\))
        (cons mode (nreverse items))))))

(defun jai-ts-mode-index--fast-type ()
  "Skip a simple named, pointer or slice type."
  (while (jai-ts-mode-index--fast-take "\\*\\|\\[\\]"))
  (jai-ts-mode-index--fast-id))

(defun jai-ts-mode-index--fast-body ()
  "Skip a procedure or aggregate body and any simple notes."
  (jai-ts-mode-index--fast-balanced ?\{ ?\})
  (while (jai-ts-mode-index--fast-take "@")
    (jai-ts-mode-index--fast-id)
    (when (eq (char-after) ?\()
      (jai-ts-mode-index--fast-balanced ?\( ?\))))
  (jai-ts-mode-index--fast-take ";"))

(defun jai-ts-mode-index--fast-proc ()
  "Read a procedure with a body or a foreign binding."
  (jai-ts-mode-index--fast-take "\\(?:inline\\|no_inline\\)\\_>")
  ;; A parenthesized constant followed by a standalone block also fits
  ;; this shape.  Only accept complete, simple parameter lists.
  (jai-ts-mode-index--fast-expect ?\()
  (unless (eq (char-after) ?\))
    (let ((more t))
      (while more
        (jai-ts-mode-index--fast-id)
        (jai-ts-mode-index--fast-expect ?:)
        (jai-ts-mode-index--fast-type)
        (setq more (jai-ts-mode-index--fast-take ",")))))
  (jai-ts-mode-index--fast-expect ?\))
  ;; A named return can have a default literal before the real body.
  ;; Only accept simple types immediately followed by a body or #foreign.
  (when (jai-ts-mode-index--fast-take "->")
    (jai-ts-mode-index--fast-type)
    (while (jai-ts-mode-index--fast-take ",")
      (jai-ts-mode-index--fast-type)))
  (if (jai-ts-mode-index--fast-take "#foreign\\_>")
      (progn
        (if (eq (char-after) ?\")
            (jai-ts-mode-index--fast-balanced ?\" ?\")
          (jai-ts-mode-index--fast-id))
        (jai-ts-mode-index--fast-expect ?\;))
    (jai-ts-mode-index--fast-body)))

(defconst jai-ts-mode-index--fast-number
  (rx (? "-") (or (seq "0x" (+ (any xdigit "_")))
                  (seq digit (* (any digit "_")) (? "." (+ (any digit "_")))))))

(defun jai-ts-mode-index--fast-value (&optional parameter)
  "Read a simple initializer, requiring a semicolon unless in a PARAMETER."
  (cond
   ((eq (char-after) ?\") (jai-ts-mode-index--fast-balanced ?\" ?\"))
   ((jai-ts-mode-index--fast-take "#type\\_>")
    (when (eq (char-after) ?\()
      (jai-ts-mode-index--fast-balanced ?\( ?\))
      (unless (jai-ts-mode-index--fast-take "->")
        (throw 'jai-fast-fallback :fallback)))
    (jai-ts-mode-index--fast-type))
   ((jai-ts-mode-index--fast-take "\\(?:true\\|false\\|null\\)\\_>"))
   ((jai-ts-mode-index--fast-take jai-ts-mode-index--fast-number)
    (while (jai-ts-mode-index--fast-take "[-+*/]")
      (unless (jai-ts-mode-index--fast-take jai-ts-mode-index--fast-number)
        (throw 'jai-fast-fallback :fallback))))
   (t
    (jai-ts-mode-index--fast-id)
    (when (eq (char-after) ?\()
      (jai-ts-mode-index--fast-balanced ?\( ?\)))))
  (unless parameter (jai-ts-mode-index--fast-expect ?\;)))

(defun jai-ts-mode-index--fast-module-parameters (file entries)
  "Prepend simple module parameters in FILE to reversed ENTRIES."
  (jai-ts-mode-index--fast-expect ?\()
  (unless (eq (char-after) ?\))
    (let ((more t))
      (while more
        (let* ((pos (point))
               (name (jai-ts-mode-index--fast-id)))
          (jai-ts-mode-index--fast-expect ?:)
          (unless (eq (char-after) ?=) (jai-ts-mode-index--fast-type))
          (when (jai-ts-mode-index--fast-take "=")
            (jai-ts-mode-index--fast-value t))
          (push (jai-ts-mode-entry-create :name name :kind "parameter"
                                          :file file :pos pos :line :unknown :scope 'module)
                entries))
        (setq more (jai-ts-mode-index--fast-take ",")))))
  (jai-ts-mode-index--fast-expect ?\))
  entries)

(defun jai-ts-mode-index--fast-decl (file scope)
  "Read a single declaration or import in FILE with SCOPE."
  (let* ((using (jai-ts-mode-index--fast-using))
         (pos (point))
         name kind spec)
    (cond
     ((eq (char-after) ?#)
      (setq spec (jai-ts-mode-index--fast-import)))
     (t
      (setq name (jai-ts-mode-index--fast-id))
      (cond
       ((and using (jai-ts-mode-index--fast-take ";"))
        (setq spec (list 'using name) name nil))
       ((jai-ts-mode-index--fast-take "::")
        (cond
         ((looking-at "#import\\_>")
          (setq spec (jai-ts-mode-index--fast-import)
                kind "const_declaration"))
         ((jai-ts-mode-index--fast-take "\\(?:struct\\|union\\)\\_>")
          (jai-ts-mode-index--fast-body)
          (setq kind "struct_declaration"))
         ((jai-ts-mode-index--fast-take "enum\\(?:_flags\\)?\\_>")
          (unless (eq (char-after) ?\{) (jai-ts-mode-index--fast-id))
          (jai-ts-mode-index--fast-body)
          (setq kind "enum_declaration"))
         ((or (eq (char-after) ?\() (looking-at "\\(?:inline\\|no_inline\\)\\_>"))
          (when using (throw 'jai-fast-fallback :fallback))
          (jai-ts-mode-index--fast-proc)
          (setq kind "procedure_declaration"))
         (t
          (jai-ts-mode-index--fast-value)
          (setq kind "const_declaration"))))
       (t
        (jai-ts-mode-index--fast-expect ?:)
        (unless (eq (char-after) ?=) (jai-ts-mode-index--fast-type))
        (setq kind "variable_declaration")
        (cond ((jai-ts-mode-index--fast-take ":")
               (setq kind "const_declaration")
               (jai-ts-mode-index--fast-value))
              ((jai-ts-mode-index--fast-take "=") (jai-ts-mode-index--fast-value))
              (t (jai-ts-mode-index--fast-expect ?\;)))))))
    (when (or name spec)
      (jai-ts-mode-entry-create
       :name name :kind (if spec "import" kind)
       :file file :pos pos :line :unknown :scope scope :spec spec :using using))))

(defun jai-ts-mode-index--fast-range (file scope entries &optional branch)
  "Prepend declarations from FILE to ENTRIES in reverse source order.
Stop at EOF or a closing brace.  A BRANCH inherits the enclosing SCOPE."
  (while (not (or (eobp) (eq (char-after) ?\})))
    (cond
     ((jai-ts-mode-index--fast-take ";"))
     ((jai-ts-mode-index--fast-take "#scope_file\\_>") (setq scope 'file))
     ((jai-ts-mode-index--fast-take "#scope_module\\_>") (setq scope 'module))
     ((jai-ts-mode-index--fast-take "#scope_export\\_>") (setq scope 'export))
     ((jai-ts-mode-index--fast-take "#assert\\_>")
      (jai-ts-mode-index--fast-balanced ?\( ?\))
      (jai-ts-mode-index--fast-expect ?\;))
     ((jai-ts-mode-index--fast-take "#\\(?:module\\|program\\)_parameters\\_>")
      (setq entries (jai-ts-mode-index--fast-module-parameters file entries))
      (when (eq (char-after) ?\()
        (setq entries (jai-ts-mode-index--fast-module-parameters file entries)))
      (jai-ts-mode-index--fast-expect ?\;))
     ((jai-ts-mode-index--fast-take "#if\\_>")
      ;; Leave nested conditionals to the parser.
      (when branch (throw 'jai-fast-fallback :fallback))
      ;; Do not skip arbitrary text before '{': a single-statement
      ;; consequence such as push_context can introduce its own block.
      (jai-ts-mode-index--fast-take "!")
      (unless (jai-ts-mode-index--fast-take "\\(?:true\\|false\\)\\_>")
        (jai-ts-mode-index--fast-id))
      (when (jai-ts-mode-index--fast-take "[=!]=")
        (jai-ts-mode-index--fast-take "\\.")
        (jai-ts-mode-index--fast-id))
      (jai-ts-mode-index--fast-expect ?\{)
      (setq entries (jai-ts-mode-index--fast-range file scope entries t))
      (jai-ts-mode-index--fast-expect ?\})
      (when (jai-ts-mode-index--fast-take "else\\_>")
        (jai-ts-mode-index--fast-expect ?\{)
        (setq entries (jai-ts-mode-index--fast-range file scope entries t))
        (jai-ts-mode-index--fast-expect ?\})))
     (t (when-let* ((entry (jai-ts-mode-index--fast-decl file scope)))
          (push entry entries)))))
  entries)

(defun jai-ts-mode-index--fast-scan (file)
  "Return lightweight entries for FILE, or :fallback for a full parse."
  (save-match-data
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search nil)
            ;; Bind in the scratch buffer.  The caller may be in any mode.
            (parse-sexp-ignore-comments t)
            (parse-sexp-lookup-properties nil))
        (with-syntax-table jai-ts-mode-index--fast-syntax-table
          (catch 'jai-fast-fallback
            ;; These constructs can affect delimiter matching or cause
            ;; Tree-sitter to recover declarations inside skipped bodies.
            ;; A non-ASCII heredoc tag may directly follow #string,
            ;; without an Emacs word boundary.
            (when (re-search-forward "#\\(?:string\\|asm\\)\\|@[a-zA-Z0-9_]*[^a-zA-Z0-9_ \t\r\n]\\|\\_<ifx\\_>" nil t)
              (throw 'jai-fast-fallback :fallback))
            (condition-case nil
                (progn
                  (jai-ts-mode-index--fast-ws)
                  (let ((entries (jai-ts-mode-index--fast-range file 'export nil)))
                    (if (eobp) (nreverse entries) :fallback)))
              (scan-error :fallback))))))))

(defvar jai-ts-mode-index--scratch nil
  "One-element list holding a lazily allocated disk scan buffer.")

(defmacro jai-ts-mode-index--with-scratch (&rest body)
  "Share a temporary buffer and its on-demand parser across BODY."
  (declare (indent 0) (debug t))
  (let ((owned (make-symbol "owned")))
    `(let* ((,owned (not jai-ts-mode-index--scratch))
            (jai-ts-mode-index--buffers (or jai-ts-mode-index--buffers
                                            (jai-ts-mode-index--buffer-table)))
            (jai-ts-mode-index--scratch (or jai-ts-mode-index--scratch (list nil))))
       (unwind-protect (progn ,@body)
         (when (and ,owned (buffer-live-p (car jai-ts-mode-index--scratch)))
           (kill-buffer (car jai-ts-mode-index--scratch)))))))

(defun jai-ts-mode-index--scan-disk (file)
  "Index unopened FILE with Tree-sitter or the optional fast scanner."
  (jai-ts-mode-index--with-scratch
    (unless (buffer-live-p (car jai-ts-mode-index--scratch))
      (setcar jai-ts-mode-index--scratch (generate-new-buffer " *jai-ts-index*" t)))
    (with-current-buffer (car jai-ts-mode-index--scratch)
      ;; Reentrant scans must not erase this buffer.
      (let ((jai-ts-mode-index--scratch nil)
            (file-name-handler-alist
             (if (or (null file-name-handler-alist) (not (file-remote-p file)))
                 nil file-name-handler-alist)))
        (erase-buffer)
        (insert-file-contents file)
        (let ((fast (if jai-ts-mode-index-fast-scan
                        (jai-ts-mode-index--fast-scan file)
                      :fallback)))
          (if (eq fast :fallback)
              ;; Return the existing parser when one is already attached.
              (jai-ts-mode-index--scan file (treesit-parser-create 'jai) t)
            fast))))))

(defun jai-ts-mode-index--file (file)
  "Prefer unsaved edits to disk.  Index unopened files without visiting them."
  (if (not file) (jai-ts-mode-index-with-gc (jai-ts-mode-index--scan nil))
    (let ((key (jai-ts-mode-index--version file))
          (old (gethash file jai-ts-mode-index--files)))
      (when jai-ts-mode-index--observed (puthash file key jai-ts-mode-index--observed))
      (if (equal key (car old))
          (progn (cl-incf jai-ts-mode-index--file-hits) (cdr old))
        (cl-incf jai-ts-mode-index--file-misses)
        (jai-ts-mode-index-with-gc
         (let* ((jai-ts-mode-index--source-version key)
                (entries
                 (if (bufferp (car key))
                     (jai-ts-mode-index--in-buffer (car key) (lambda () (jai-ts-mode-index--scan file)))
                   (jai-ts-mode-index--scan-disk file))))
           (puthash file (cons key entries) jai-ts-mode-index--files)
           entries))))))

(defun jai-ts-mode-index--loads (file)
  "Find #load edges, reusing indexed remote sources on the forward walk."
  (let ((key (jai-ts-mode-index--version file))
        (old (gethash file jai-ts-mode-index--edges)))
    (when jai-ts-mode-index--observed (puthash file key jai-ts-mode-index--observed))
    (unless (equal key (car old))
      (let ((loads
             (when (or (bufferp (car key))
                       ;; Index the first download instead of fetching a
                       ;; sibling again when the application loads it.
                       (file-remote-p file)
                       (with-temp-buffer
                         (insert-file-contents file)
                         (search-forward "#load" nil t)))
               (cl-loop for e in (jai-ts-mode-index--file file)
                        when (eq (car (jai-ts-mode-entry-spec e)) 'load)
                        collect e))))
        (puthash file (setq old (cons key loads)) jai-ts-mode-index--edges)))
    (delq nil (mapcar #'jai-ts-mode-index-target (cdr old)))))

(defun jai-ts-mode-index--parents (file)
  "Discover reverse edges in nearby directories without scanning whole trees."
  (let* ((local (not (file-remote-p file)))
         (dir (file-name-directory file))
         (stops (if local
                    (list "/" (expand-file-name "~/") (expand-file-name temporary-file-directory))
                  (let ((remote (file-remote-p file)))
                    (list (concat remote "/") (expand-file-name (concat remote "~/"))))))
         parents)
    (dotimes (_ 5)
      (when (and dir (not (member dir stops))
                 (let ((file-name-handler-alist (if local nil file-name-handler-alist)))
                   (and (file-accessible-directory-p dir) (file-readable-p dir))))
        ;; A newly created sibling can be a reverse #load edge.
        (when jai-ts-mode-index--observed
          (puthash dir (jai-ts-mode-index--version dir) jai-ts-mode-index--observed))
        ;; TRAMP can cache the entire listing in one round trip.
        (let ((candidates (if local
                              (let ((file-name-handler-alist nil))
                                (directory-files dir t "\\.jai\\'" t))
                            (mapcar #'car (directory-files-and-attributes dir t "\\.jai\\'" t)))))
          (dolist (candidate candidates)
            (when (and (not (equal candidate file))
                       (let ((file-name-handler-alist (if local nil file-name-handler-alist)))
                         (or (jai-ts-mode-index--readable-p candidate)
                             ;; A dangling link can become a loader without
                             ;; changing this directory's modification time.
                             (when jai-ts-mode-index--observed
                               (puthash candidate :missing jai-ts-mode-index--observed)
                               nil)))
                       (member file (jai-ts-mode-index--loads candidate)))
              (push candidate parents))))
        (setq dir (let ((file-name-handler-alist (if local nil file-name-handler-alist)))
                    (unless (or (equal dir (file-name-directory (directory-file-name dir)))
                                (file-exists-p (expand-file-name ".git" dir))
                                (file-exists-p (expand-file-name "module.jai" dir)))
                      (file-name-directory (directory-file-name dir)))))))
    parents))

(defun jai-ts-mode-index--dir-truename (dir directories)
  "Resolve DIR with trailing slash, caching ancestor directories."
  (or (gethash dir directories)
      (let* ((clean (directory-file-name dir))
             (parent (file-name-directory clean)))
        (puthash dir
                 (if (or (null parent) (equal parent dir)
                         (string-match-p "/\\.\\.?\\(?:/\\|\\'\\)" dir)
                         (file-symlink-p clean))
                     (file-name-as-directory (file-truename dir))
                   (concat (jai-ts-mode-index--dir-truename parent directories)
                           (file-name-nondirectory clean) "/"))
                 directories))))

(defun jai-ts-mode-index--canonical (file directories &optional regular)
  "Resolve FILE, sharing parent directory truenames for one load traversal.
REGULAR means file attributes already ruled out a leaf symlink."
  (let ((file-name-handler-alist
         (if (or (null file-name-handler-alist) (not (file-remote-p file)))
             nil file-name-handler-alist)))
    (let ((target (if (or (not directories) (memq system-type '(windows-nt ms-dos cygwin))
                          (not (file-name-absolute-p file)) (and (not regular) (file-symlink-p file)))
                      (file-truename file)
                    (concat (jai-ts-mode-index--dir-truename (file-name-directory file) directories)
                            (file-name-nondirectory file)))))
      ;; An edited alias detached by retargeting must not mask an independent
      ;; import of its new target (or be masked by that import).
      (if-let* ((buf (and jai-ts-mode-index--buffers (gethash file (car jai-ts-mode-index--buffers))))
                ((buffer-modified-p buf))
                (visited (buffer-local-value 'buffer-file-truename buf))
                ((not (equal visited (abbreviate-file-name target)))))
          file
        target))))

(defun jai-ts-mode-index--observe-alias (file)
  "Track FILE even if another spelling already supplied its declarations.
An import or load through a symlink can be retargeted independently."
  (when (and file jai-ts-mode-index--observed
             (not (gethash file jai-ts-mode-index--observed)))
    (puthash file (jai-ts-mode-index--version file) jai-ts-mode-index--observed)))

(defun jai-ts-mode-index--closure (file &optional reverse anonymous-entries)
  "Visit #load edges once.  REVERSE includes verified parent source files.
Reuse ANONYMOUS-ENTRIES for a root without a visited file."
  (let ((todo (list file)) (seen (make-hash-table :test #'equal))
        (directories (or jai-ts-mode-index--directories
                         (make-hash-table :test #'equal)))
        result)
    ;; Only climb from the source and its parents.  A shared dependency
    ;; does not make every other application loading it part of ours.
    (when (and file reverse)
      (let ((up (list file)))
        (while up
          (dolist (parent (jai-ts-mode-index--parents (pop up)))
            (unless (member parent todo)
              (push parent todo)
              (push parent up))))))
    (while todo
      (let* ((path (pop todo))
             (key (and path (jai-ts-mode-index--canonical path directories))))
        (if (gethash key seen)
            (jai-ts-mode-index--observe-alias path)
          (puthash key t seen)
          (let ((entries (if (and (not path) anonymous-entries) anonymous-entries
                           (jai-ts-mode-index--file path))))
            (push (cons path entries) result)
            (dolist (e entries)
              (when (eq (car (jai-ts-mode-entry-spec e)) 'load)
                (when-let* ((target (jai-ts-mode-index-target e)))
                  (push target todo))))))))
    (nreverse result)))

(defvar jai-ts-mode-index--graph nil
  "Application graph shared by a single cross-file lookup.")

(defun jai-ts-mode-index--application ()
  (or jai-ts-mode-index--graph (jai-ts-mode-index--discover)))

(defun jai-ts-mode-index--project-root-p (dir)
  "Return non-nil for a project boundary used in sibling entry discovery."
  (seq-some (lambda (name) (file-exists-p (expand-file-name name dir)))
            '(".git" "jails.json" ".projectile")))

(defun jai-ts-mode-index--sibling-application (file)
  "Find a unique sibling main.jai whose literal #load chain reaches FILE.
Only probe immediate subdirectories of a project root."
  (let* ((dir (file-name-directory file))
         (root (file-name-directory (directory-file-name dir)))
         result)
    (when (and root (not (equal dir root))
               (not (member (file-name-nondirectory file) '("main.jai" "module.jai")))
               (jai-ts-mode-index--project-root-p root)
               (file-readable-p root) (file-accessible-directory-p root)
               (not (jai-ts-mode-index--project-root-p dir))
               (not (file-exists-p (expand-file-name "module.jai" dir))))
      ;; The reverse search already observes ROOT for newly added directories.
      (catch 'ambiguous
        (dolist (item (directory-files-and-attributes root t "^[^.]" t) result)
          (when-let* (((eq t (file-attribute-type (cdr item))))
                      (sibling (file-name-as-directory (car item)))
                      ((not (equal sibling dir)))
                      (entry (jai-ts-mode-index-resolve '(load "main.jai") sibling))
                      ((not (jai-ts-mode-index--project-root-p sibling)))
                      (graph (jai-ts-mode-index--closure entry))
                      ((assoc file graph)))
            (when result (throw 'ambiguous nil))
            (setq result graph)))))))

(defun jai-ts-mode-index--discover ()
  "Prefer the configured entry point only when it loads this source."
  (let* ((file buffer-file-name)
         (root (and file (jai-ts-mode-index-entry)))
         (graph (and root (jai-ts-mode-index-same-host-p root file)
                     (if (file-regular-p root) (jai-ts-mode-index--closure root)
                       (when jai-ts-mode-index--observed
                         (puthash root :missing jai-ts-mode-index--observed))
                       nil))))
    (if (and graph (assoc file graph)) graph
      (let ((nearby (jai-ts-mode-index--closure file t)))
        ;; A verified parent precedes FILE in the reverse traversal.
        (or (and file (equal file (caar nearby))
                 (jai-ts-mode-index--sibling-application file))
            nearby)))))

(defun jai-ts-mode-index--allowed (filter name)
  (pcase filter
    (`("only" . ,names) (member name names))
    (`("except" . ,names) (not (member name names)))
    (_ t)))

(defun jai-ts-mode-index--table (entries)
  "Build a name table preserving overloads."
  (let ((table (make-hash-table :test #'equal :size (max 16 (length entries)))))
    (dolist (e (reverse entries))
      (when-let* ((name (jai-ts-mode-entry-name e)))
        (push e (gethash name table))))
    table))

(defun jai-ts-mode-index--imports (entries aliases visited)
  "Resolve open imports and standalone using statements in ENTRIES."
  (let ((seen-modules (make-hash-table :test #'equal))
        (seen-entries (make-hash-table :test #'eq))
        result)
    (dolist (entry entries)
      (let* ((filter (jai-ts-mode-entry-using entry))
             (spec (jai-ts-mode-entry-spec entry))
             (source (if (eq (car spec) 'using)
                         (seq-find (lambda (e)
                                     (and (equal (jai-ts-mode-entry-name e) (cadr spec))
                                          (or (not (eq (jai-ts-mode-entry-scope e) 'file))
                                              (equal (jai-ts-mode-entry-file e)
                                                     (jai-ts-mode-entry-file entry)))))
                                   aliases)
                       entry)))
        (when (and source spec (or filter (null (jai-ts-mode-entry-name entry))))
          (when-let* ((file (jai-ts-mode-index-target source)))
            (let ((unfiltered (not (consp filter))))
              (unless (gethash file seen-modules)
                (when unfiltered (puthash file t seen-modules))
                (dolist (e (jai-ts-mode-index--exports file visited))
                  (when (and (not (gethash e seen-entries))
                             (or unfiltered
                                 (jai-ts-mode-index--allowed filter (jai-ts-mode-entry-name e))))
                    (puthash e t seen-entries)
                    (push e result)))))))))
    (nreverse result)))

(defvar jai-ts-mode-index--memo nil)
(defvar jai-ts-mode-index--file-modules nil
  "Map source files to their single declaring module root during a build.")
(defvar jai-ts-mode-index--table-modules
  (make-hash-table :test #'eq :weakness 'key)
  "Map namespace hash tables to their file-to-module-root tables.")

(defun jai-ts-mode-index--cut-path (visited stop)
  "Limit memoization on the current path to the lifetime of STOP.
STOP is a tail of VISITED at a back edge.  A second path to the same
module may reuse its partial exports while that ancestor is still active."
  (while (not (eq visited stop))
    (let* ((key (pop visited)) (old (gethash key jai-ts-mode-index--memo)))
      ;; For multiple back edges, keep the innermost blocking ancestor.
      (when (or (not (eq (car-safe old) :cut)) (> (length stop) (length (cadr old))))
        (puthash key (list :cut stop) jai-ts-mode-index--memo)))))

(defun jai-ts-mode-index--exports (file &optional visited)
  (let* ((key (jai-ts-mode-index--canonical
               file (or jai-ts-mode-index--directories
                        (make-hash-table :test #'equal))))
         (cached (gethash key jai-ts-mode-index--memo :absent))
         (cut (and (eq (car-safe cached) :cut) (cadr cached)))
         (cycle (member key visited)))
    ;; Nil is a valid result.  Rewalking diamonds of empty modules can
    ;; otherwise take exponential time.
    (prog1
        (cond
         (cycle (jai-ts-mode-index--cut-path visited cycle) nil)
         ((and cut (eq cut (member (car cut) visited)))
          (jai-ts-mode-index--cut-path visited cut)
          (cddr cached))
         ((and (not cut) (not (eq cached :absent))) cached)
         (t
          (when cut (remhash key jai-ts-mode-index--memo))
          (let* ((result (jai-ts-mode-index--read-exports file key visited))
                 (marker (gethash key jai-ts-mode-index--memo)))
            (if (eq (car-safe marker) :cut)
                (setcdr (cdr marker) result)
              (puthash key result jai-ts-mode-index--memo))
            result)))
      (jai-ts-mode-index--observe-alias file))))

(defvar jai-ts-mode-index--module-closures nil
  "Forward load graphs shared by imports during one reference search.")

(defun jai-ts-mode-index--module-closure (file)
  "Reuse FILE's forward loads, recording dependencies in each caller.
Key by the exact spelling because relative loads can differ across aliases.
Keep the observations too, including missing loads and duplicate aliases."
  (if (not jai-ts-mode-index--module-closures) (jai-ts-mode-index--closure file)
    (let ((saved (gethash file jai-ts-mode-index--module-closures)))
      (unless saved
        (let ((jai-ts-mode-index--observed (make-hash-table :test #'equal)))
          (setq saved (cons (jai-ts-mode-index--closure file) jai-ts-mode-index--observed))
          (puthash file saved jai-ts-mode-index--module-closures)))
      (when jai-ts-mode-index--observed
        (maphash (lambda (path version) (puthash path version jai-ts-mode-index--observed))
                 (cdr saved)))
      (car saved))))

(defun jai-ts-mode-index--read-exports (file key &optional visited)
  "Follow public imports, stopping cycles on the current path."
  (unless (member key visited)
    (let* ((dirs (or jai-ts-mode-index--directories (make-hash-table :test #'equal)))
           (closure (jai-ts-mode-index--module-closure file))
           (entries
            (cl-loop for (path . items) in closure
                     for existing = (and jai-ts-mode-index--file-modules
                                         (gethash path jai-ts-mode-index--file-modules))
                     for share = (and jai-ts-mode-index--file-modules
                                      (or (null existing) (equal existing file)))
                     do (when jai-ts-mode-index--imported
                          (puthash (jai-ts-mode-index--canonical path dirs)
                                   t jai-ts-mode-index--imported))
                     when share do (puthash path file jai-ts-mode-index--file-modules)
                     append (cl-loop for e in items
                                     when (and (eq (jai-ts-mode-entry-scope e) 'export)
                                               (not (eq (car (jai-ts-mode-entry-spec e)) 'load)))
                                     collect (if share e
                                               (let ((copy (copy-jai-ts-mode-entry e)))
                                                 (setf (jai-ts-mode-entry-module copy) file)
                                                 copy)))))
           (own (seq-filter #'jai-ts-mode-entry-name entries))
           ;; A public using can refer to an alias hidden from callers.
           ;; Only collect its lexical environment if one actually occurs.
           (aliases
            (when (seq-some (lambda (e) (eq (car (jai-ts-mode-entry-spec e)) 'using)) entries)
              (let (private shared)
                (dolist (source closure)
                  (dolist (e (cdr source))
                    (when (jai-ts-mode-entry-name e)
                      (if (eq (jai-ts-mode-entry-scope e) 'file)
                          (push e private)
                        (push e shared)))))
                (nconc private shared)))))
      (append own (jai-ts-mode-index--imports entries aliases (cons key visited))))))

(defvar jai-ts-mode-index-typing nil
  "Bind non-nil to reuse dependency snapshots for interactive hints.")
(defvar-local jai-ts-mode-index--timer nil)

;; Retain a typing snapshot only for edits inside one top-level procedure
;; whose braces still bound the same block.  Navigation uses fresh positions.
(defvar-local jai-ts-mode-index--body nil)
(defvar-local jai-ts-mode-index--current nil)
(defvar-local jai-ts-mode-index--tick nil)
(defvar-local jai-ts-mode-index--fingerprint nil)
(defvar-local jai-ts-mode-index--locations nil)

(defun jai-ts-mode-index--entry-current-p (entry)
  "Check ENTRY against its original scan, even after file cache eviction."
  (let ((version (jai-ts-mode-entry-version entry)))
    (cond
     ((not version) (numberp (jai-ts-mode-entry-line entry))) ; Local or anonymous.
     ((eq (car version) (current-buffer))
      (or (equal (cdr version) (jai-ts-mode-index--buffer-stamp))
          ;; The typing overlay tracks edits within a procedure body.
          (and jai-ts-mode-index--body
               (equal jai-ts-mode-index--tick (buffer-chars-modified-tick))
               jai-ts-mode-index--current
               (eq version (jai-ts-mode-entry-version (car jai-ts-mode-index--current))))))
     (t (condition-case nil
            (jai-ts-mode-index--unchanged-p (jai-ts-mode-entry-file entry) version)
          (file-error nil))))))

(defun jai-ts-mode-index--changed (beg end old)
  (when jai-ts-mode-index--body
    (if (and (> beg (car jai-ts-mode-index--body))
             (< (+ beg old) (cdr jai-ts-mode-index--body)))
        (progn
          (cl-incf (cdr jai-ts-mode-index--body) (- end beg old))
          (setq jai-ts-mode-index--tick (buffer-chars-modified-tick)))
      (setq jai-ts-mode-index--body nil))))

(defun jai-ts-mode-index--bounds ()
  (when-let* ((node (treesit-node-at (point) 'jai))
              (proc (jai-ts-mode--binding-root node))
              (block (jai-ts-mode-index-child proc "block"))
              ((not (treesit-node-check (treesit-node-child block -1) 'missing)))
              ((< (treesit-node-start block) (point) (treesit-node-end block))))
    (cons (treesit-node-start block) (treesit-node-end block))))

(defun jai-ts-mode-index-position (entry)
  "Track aggregate and import declarations across procedure body edits."
  (or (when-let* (jai-ts-mode-index-typing jai-ts-mode-index--locations
                  (marker (gethash entry jai-ts-mode-index--locations)))
        (marker-position marker))
      (jai-ts-mode-entry-pos entry)))

(defun jai-ts-mode-index--current-source ()
  (let ((bounds (jai-ts-mode-index--bounds)))
    (unless (and bounds (equal bounds jai-ts-mode-index--body)
                 (equal jai-ts-mode-index--tick (buffer-chars-modified-tick)))
      (let ((entries (jai-ts-mode-index--file buffer-file-name)))
        (unless (and jai-ts-mode-index--fingerprint (eq entries jai-ts-mode-index--current))
          (setq jai-ts-mode-index--current entries
                jai-ts-mode-index--locations (make-hash-table :test #'eq)
                jai-ts-mode-index--fingerprint
                (cons t (cl-loop for e in entries
                                 do (when (and (jai-ts-mode-entry-name e)
                                               (member (jai-ts-mode-entry-kind e)
                                                       '("struct_declaration" "enum_declaration" "import")))
                                      (puthash e (copy-marker (jai-ts-mode-entry-pos e))
                                               jai-ts-mode-index--locations))
                                 when (jai-ts-mode-entry-spec e)
                                 collect (list (jai-ts-mode-entry-name e) (jai-ts-mode-entry-spec e)
                                               (jai-ts-mode-entry-using e) (jai-ts-mode-entry-scope e)))))))
      (setq jai-ts-mode-index--body bounds
            jai-ts-mode-index--tick (buffer-chars-modified-tick))
      (add-hook 'after-change-functions #'jai-ts-mode-index--changed nil t))
    jai-ts-mode-index--current))

(defun jai-ts-mode-index--visiting ()
  "Return stable version keys for visiting Jai buffers."
  (sort (cl-loop for buf in (buffer-list)
                 for file = (buffer-file-name buf)
                 when (and file (string-suffix-p ".jai" file)
                           (not (eq buf (current-buffer))))
                 collect (list file buf (buffer-chars-modified-tick buf)))
        (lambda (a b) (string< (car a) (car b)))))

(defun jai-ts-mode-index--key ()
  "Track imports, shadowing declarations and unsaved source edits."
  (list buffer-file-name default-directory jai-ts-mode-entry-file
        jai-ts-mode-jai-directory jai-ts-mode-module-path jai-ts-mode-index--fingerprint
        (jai-ts-mode-index--visiting)))

(defun jai-ts-mode-index--dependencies (namespace &optional include-current)
  "Return the imported table and shared declarations for NAMESPACE.
With INCLUDE-CURRENT keep the whole graph in source order for shared use."
  (jai-ts-mode-index--with-scratch
    (let ((jai-ts-mode-index--memo (make-hash-table :test #'equal))
          (jai-ts-mode-index--file-modules (make-hash-table :test #'equal))
          (jai-ts-mode-index--directories (or jai-ts-mode-index--directories
                                              (make-hash-table :test #'equal)))
          (jai-ts-mode-index--module-dirs-cache (or jai-ts-mode-index--module-dirs-cache
                                                    (make-hash-table :test #'equal)))
          (inside (eq (car-safe namespace) 'inside))
          private hidden shared imported preload others)
      ;; Inside a declaration, resolve private types in its own file.  A nil
      ;; module root means a sibling in the current application's load graph.
      (pcase-dolist (`(,file . ,entries)
                     (cond ((and inside (nth 1 namespace))
                            (jai-ts-mode-index--module-closure (nth 1 namespace)))
                           ((or inside (not (consp namespace))) (jai-ts-mode-index--application))))
        (when file
          (puthash file (if (and inside (nth 1 namespace)) (nth 1 namespace) :app)
                   jai-ts-mode-index--file-modules))
        (dolist (e entries)
          (unless (eq (car (jai-ts-mode-entry-spec e)) 'load)
            (if (eq (jai-ts-mode-entry-scope e) 'file)
                (if (equal file (if inside (nth 2 namespace) buffer-file-name))
                    (push e private)
                  ;; A sibling may open its private alias with a public using.
                  (when (jai-ts-mode-entry-spec e) (push e hidden)))
              (when (or include-current (not (equal file buffer-file-name))) (push e others))
              (push e shared)))))
      (let ((aliases (append private shared)))
        (cond
         ((or inside (null namespace))
          (setq imported (jai-ts-mode-index--imports aliases (nconc hidden aliases) nil))
          (when-let* ((sdk (jai-ts-mode-index-sdk))
                      (file (expand-file-name "modules/Preload.jai" sdk))
                      ((jai-ts-mode-index-same-host-p file (jai-ts-mode-index-directory))))
            (cond ((jai-ts-mode-index--readable-p file)
                   (setq preload (jai-ts-mode-index--exports file)))
                  (jai-ts-mode-index--observed
                   (puthash file :missing jai-ts-mode-index--observed)))))
         ((eq (car-safe namespace) 'open)
          (setq imported
                (jai-ts-mode-index--imports
                 (mapcar (lambda (spec)
                           (jai-ts-mode-entry-create :spec spec :file buffer-file-name))
                         (cdr namespace))
                 nil nil)))
         ((consp namespace) (setq imported (jai-ts-mode-index--exports (cdr namespace))))
         (namespace
          (when-let* ((entry (seq-find (lambda (e) (equal namespace (jai-ts-mode-entry-name e)))
                                       aliases))
                      (target (jai-ts-mode-index-target entry)))
            (setq imported (jai-ts-mode-index--exports target))))))
      (let ((table (if (null preload)
                       (jai-ts-mode-index--table imported)
                     (let ((tbl (jai-ts-mode-index--table imported)))
                       (maphash (lambda (name values)
                                  (unless (gethash name tbl) (puthash name values tbl)))
                                (jai-ts-mode-index--table preload))
                       tbl))))
        (when inside
          (dolist (tier (list shared private))
            (maphash (lambda (name values) (puthash name values table))
                     (jai-ts-mode-index--table tier))))
        (puthash table jai-ts-mode-index--file-modules jai-ts-mode-index--table-modules)
        (cons table (nreverse others))))))

(defun jai-ts-mode-index--overloads (entries imports)
  "Combine procedure overloads, preserving ordinary name shadowing."
  (if (and entries imports (not (eq entries imports))
           (cl-loop for e in entries always (equal (jai-ts-mode-entry-kind e) "procedure_declaration"))
           (cl-loop for e in imports always (equal (jai-ts-mode-entry-kind e) "procedure_declaration")))
      (append entries imports)
    entries))

;; A shared application owns imported and module-level declarations.  Never
;; mutate its tables when a file has private names or an edited declaration.
(cl-defstruct (jai-ts-mode-index--base (:constructor jai-ts-mode-index--make-base))
  imports public sources aliases expires versions names imported modules buckets alternatives)
(cl-defstruct (jai-ts-mode-index--view (:constructor jai-ts-mode-index--make-view))
  base overlay matches)

(defun jai-ts-mode-index--overlay (deps entries)
  "Preserve import layers even for a transient reference search."
  (let (shared private)
    (dolist (e entries)
      (if (eq (jai-ts-mode-entry-scope e) 'file) (push e private) (push e shared)))
    (jai-ts-mode-index--make-view
     :base (jai-ts-mode-index--make-base
            :imports (car deps) :modules (gethash (car deps) jai-ts-mode-index--table-modules)
            :public (jai-ts-mode-index--table (append (nreverse shared) (cdr deps))))
     :overlay (jai-ts-mode-index--table (nreverse private)))))

(defvar jai-ts-mode-index--applications
  (make-hash-table :test #'equal :weakness 'value)
  "Application indexes retained only while a snapshot uses them.")

(defun jai-ts-mode-index--application-key (graph)
  "Identify the load graph and module search settings.
A private import or a private name masking a using target needs its own
resolution context.  Ordinary private declarations stay in the overlay."
  (let (private using isolated)
    (pcase-dolist (`(,file . ,entries) graph)
      (dolist (e entries)
        (let ((spec (jai-ts-mode-entry-spec e)))
          (cond
           ((eq (jai-ts-mode-entry-scope e) 'file)
            (when (equal file buffer-file-name)
              (when (and spec (not (eq (car spec) 'load))) (setq isolated t))
              (push (jai-ts-mode-entry-name e) private)))
           ((eq (car spec) 'using) (push (cadr spec) using))))))
    ;; Traversal order determines the order of overloads from other files.
    (list (mapcar #'car graph)
          (when (or isolated (seq-intersection private using #'equal)) buffer-file-name)
          (when-let* ((sdk (jai-ts-mode-index-sdk))) (expand-file-name sdk))
          jai-ts-mode-module-path)))

(defun jai-ts-mode-index--dep-signature (entries base)
  "Return dependency directives and alias-shadowing declarations in ENTRIES."
  (cons (cl-loop for e in entries
                 when (jai-ts-mode-entry-spec e)
                 collect (list (jai-ts-mode-entry-name e)
                               (jai-ts-mode-entry-spec e)
                               (jai-ts-mode-entry-using e)
                               (jai-ts-mode-entry-scope e)))
        (jai-ts-mode-index--shadowing entries base)))

(defun jai-ts-mode-index--unchanged-p (file previous &optional now)
  "Check FILE against PREVIOUS, including import search precedence."
  (if (eq previous :missing)
      (not (jai-ts-mode-index--readable-p file))
    (let ((now-ver (jai-ts-mode-index--version file now)))
      (and now-ver
           (if (bufferp (car now-ver))
               (and (file-readable-p file)
                    (or (equal previous now-ver)
                        ;; A clean buffer opened after the original scan can still
                        ;; share declarations with its on-disk version.
                        (and (not (bufferp (car previous)))
                             (with-current-buffer (car now-ver)
                               (and (not (buffer-modified-p))
                                    (equal (visited-file-modtime) (car previous))
                                    (equal previous (jai-ts-mode-index--disk-version file))
                                    (or (null (nth 4 previous))
                                        (equal (nth 4 previous)
                                               (file-truename (buffer-file-name)))))))))
             (equal previous now-ver))))))

(defun jai-ts-mode-index--fresh-p (base checked &optional current-file current-entries graph-entries)
  "Validate BASE, reusing versions CHECKED during the current graph walk.
Allow CURRENT-FILE to differ when overlaid without changing imports or aliases."
  (let* ((file-name-handler-alist (and (file-remote-p (jai-ts-mode-index-directory))
                                      file-name-handler-alist))
         (now (float-time))
         (dirs (or jai-ts-mode-index--directories (make-hash-table :test #'equal)))
         (imported (jai-ts-mode-index--base-imported base))
         (original-pair (and current-file
                             (not (and imported
                                       (gethash (jai-ts-mode-index--canonical current-file dirs)
                                                imported)))
                             (assoc current-file (jai-ts-mode-index--base-sources base))))
         (allow-current nil))
    (when (cl-loop for file being the hash-keys of (jai-ts-mode-index--base-versions base)
                   using (hash-values previous)
                   always
                   (or (and previous (equal previous (gethash file checked)))
                       (if (and original-pair (equal file current-file))
                           (progn
                             (when (null allow-current)
                               (let ((orig-sig (jai-ts-mode-index--dep-signature
                                                (cdr original-pair) base)))
                                 (setq allow-current
                                       (if (and (equal (jai-ts-mode-index--dep-signature
                                                        current-entries base)
                                                       orig-sig)
                                                (or (eq graph-entries current-entries)
                                                    (equal (jai-ts-mode-index--dep-signature
                                                            graph-entries base)
                                                           orig-sig)))
                                           t 'no))))
                             (eq allow-current t))
                         (jai-ts-mode-index--unchanged-p file previous now))))
      (setf (jai-ts-mode-index--base-expires base) (+ 3 now))
      t)))

(defun jai-ts-mode-index--base-for-buffer (entries)
  "Rediscover the load graph and validate every dependency before reuse."
  (jai-ts-mode-index--with-scratch
    (let* ((jai-ts-mode-index--directories (or jai-ts-mode-index--directories
                                               (make-hash-table :test #'equal)))
           (jai-ts-mode-index--module-dirs-cache (or jai-ts-mode-index--module-dirs-cache
                                                     (make-hash-table :test #'equal)))
           (graph (if buffer-file-name (jai-ts-mode-index--application)
                    (jai-ts-mode-index--closure nil nil entries)))
           (key (and buffer-file-name (jai-ts-mode-index--application-key graph)))
           (old (and key (gethash key jai-ts-mode-index--applications)))
           (checked (make-hash-table :test #'equal)))
      (when key
        (dolist (source graph)
          (puthash (car source) (car (gethash (car source) jai-ts-mode-index--files)) checked)))
      (if (and old (jai-ts-mode-index--fresh-p old checked buffer-file-name entries
                                               (cdr (assoc buffer-file-name graph))))
          (progn (cl-incf jai-ts-mode-index--application-hits) old)
        (cl-incf jai-ts-mode-index--application-misses)
        (let* ((jai-ts-mode-index--graph graph)
               (jai-ts-mode-index--observed checked)
               (jai-ts-mode-index--imported (make-hash-table :test #'equal))
               ;; The overlay alone promotes the current file's overloads.
               (deps (jai-ts-mode-index--dependencies nil t))
               (public (cdr deps))
               (base (jai-ts-mode-index--make-base
                      :imports (car deps) :public (jai-ts-mode-index--table public)
                      :sources graph :versions jai-ts-mode-index--observed
                      :imported jai-ts-mode-index--imported
                      :modules (gethash (car deps) jai-ts-mode-index--table-modules)
                      :aliases (cl-loop for e in public when (jai-ts-mode-entry-spec e)
                                        collect (jai-ts-mode-entry-name e))
                      :expires (+ 3 (float-time)))))
          (when key
            (puthash key base jai-ts-mode-index--applications))
          base)))))

(defun jai-ts-mode-index--conditional-arms (node)
  "Return the enclosing static (IF-POSITION . ARM) pairs of NODE."
  (let (parent arms)
    (while (setq parent (treesit-node-parent node))
      (when (and (equal (treesit-node-type parent) "static_if_statement")
                 (member (treesit-node-field-name node) '("consequence" "alternative")))
        (push (cons (treesit-node-start parent) (treesit-node-field-name node)) arms))
      (setq node parent))
    arms))

(defun jai-ts-mode-index--opposite-arm-p (entry arms)
  "Whether ENTRY is in a branch incompatible with ARMS in the same file."
  (let ((node (treesit-node-at (jai-ts-mode-index-position entry) 'jai)))
    (cl-loop for (pos . arm) in (jai-ts-mode-index--conditional-arms node)
             for match = (assq pos arms)
             thereis (and match (not (equal arm (cdr match)))))))

(defun jai-ts-mode-index--opposite-loads (load incoming loaders)
  "Find direct leaves opposite LOAD within its parsed parent file."
  (when-let* (((not (treesit-node-check (treesit-buffer-root-node 'jai) 'has-error)))
              (arms (jai-ts-mode-index--conditional-arms
                     (treesit-node-at (jai-ts-mode-entry-pos load) 'jai))))
    (cl-loop for path being the hash-keys of incoming using (hash-values other)
             when (and (not (eq other :multiple))
                       (not (gethash path loaders))
                       (equal (jai-ts-mode-entry-file load) (jai-ts-mode-entry-file other))
                       (jai-ts-mode-index--opposite-arm-p other arms))
             collect path)))

(defun jai-ts-mode-index--alternative-leaves (graph file)
  "Find sibling leaves loaded exclusively in arms incompatible with FILE.
Only use direct, unique #load edges from one common parent.  Keep both
branches visible in that parent, and never evaluate the condition."
  (let ((incoming (make-hash-table :test #'equal))
        (loaders (make-hash-table :test #'equal))
        (paths (make-hash-table :test #'equal)))
    (catch 'uncertain
      (dolist (source graph) (puthash (car source) t paths))
      (pcase-dolist (`(,path . ,entries) graph)
        (dolist (entry entries)
          (when (eq (car (jai-ts-mode-entry-spec entry)) 'load)
            (when (equal path file) (throw 'uncertain nil))
            (puthash path t loaders)
            (when-let* ((target (jai-ts-mode-index-target entry)))
              ;; A second spelling of a canonical path could be another
              ;; incoming edge.  Do not attempt a proof in that graph.
              (unless (gethash target paths)
                (jai-ts-mode-index--observe-alias target)
                (throw 'uncertain nil))
              (puthash target (if (gethash target incoming) :multiple entry) incoming)))))
      (when-let* ((load (gethash file incoming))
                  ((not (eq load :multiple))))
        (jai-ts-mode-index--read-source
         load (lambda () (jai-ts-mode-index--opposite-loads load incoming loaders)))))))

(defun jai-ts-mode-index--alternatives (base)
  "Cache only the most recent leaf proof for a validated BASE."
  (unless (equal buffer-file-name (car (jai-ts-mode-index--base-alternatives base)))
    ;; A previously missing load can become a second path to an existing
    ;; leaf without changing the list of files in the canonical graph.
    (let ((jai-ts-mode-index--observed (jai-ts-mode-index--base-versions base)))
      (setf (jai-ts-mode-index--base-alternatives base)
            (cons buffer-file-name
                  (jai-ts-mode-index--alternative-leaves
                   (jai-ts-mode-index--base-sources base) buffer-file-name)))))
  (cdr (jai-ts-mode-index--base-alternatives base)))

(defun jai-ts-mode-index--file-view (base entries)
  "Overlay private declarations and replace stale names from this file."
  (let* ((public (jai-ts-mode-index--base-public base))
         (original (cdr (assoc buffer-file-name (jai-ts-mode-index--base-sources base))))
         (overlay (make-hash-table :test #'equal))
         (changed (not (eq original entries)))
         private local)
    (dolist (entry entries)
      (if (eq 'file (jai-ts-mode-entry-scope entry)) (push entry private)
        (when (or changed (cdr (gethash (jai-ts-mode-entry-name entry) public)))
          (push entry local))))
    ;; Put this file's overloads first even if another file warmed the base.
    (when (or changed local)
      (let ((current (jai-ts-mode-index--table (nreverse local))))
        (dolist (e (and changed original))
          (when-let* ((name (jai-ts-mode-entry-name e)))
            (unless (gethash name current) (puthash name nil current))))
        (maphash
         (lambda (name values)
           (let ((others (seq-remove (lambda (e) (equal (jai-ts-mode-entry-file e) buffer-file-name))
                                     (gethash name public))))
             ;; Only competing aggregate declarations need branch analysis.
             (when-let* ((others) (values) (buffer-file-name)
                         ((member (jai-ts-mode-entry-kind (car values))
                                  '("struct_declaration" "enum_declaration")))
                         (excluded (jai-ts-mode-index--alternatives base)))
               (setq others (seq-remove (lambda (e) (member (jai-ts-mode-entry-file e) excluded))
                                        others)))
             (puthash name (or (append values others)
                               (gethash name (jai-ts-mode-index--base-imports base)))
                      overlay)))
         current)))
    (maphash (lambda (name values) (puthash name values overlay))
             (jai-ts-mode-index--table (nreverse private)))
    (jai-ts-mode-index--make-view :base base :overlay overlay)))

(defun jai-ts-mode-index-module-of (entry view)
  "Return the declaring module root for ENTRY within VIEW, or nil."
  (or (jai-ts-mode-entry-module entry)
      (when-let* ((file (jai-ts-mode-entry-file entry))
                  (modules (cond ((hash-table-p view)
                                  (gethash view jai-ts-mode-index--table-modules))
                                 ((jai-ts-mode-index--view-p view)
                                  (jai-ts-mode-index--base-modules
                                   (jai-ts-mode-index--view-base view)))))
                  (root (gethash file modules)))
        (unless (eq root :app) root))))

(defun jai-ts-mode-index-get (name view)
  "Look up NAME in a layered VIEW or an ordinary member table."
  (if (hash-table-p view) (gethash name view)
    (let ((base (jai-ts-mode-index--view-base view)))
      (gethash name (jai-ts-mode-index--view-overlay view)
               (or (gethash name (jai-ts-mode-index--base-public base))
                   (gethash name (jai-ts-mode-index--base-imports base)))))))

(defun jai-ts-mode-index-call-entries (name view)
  "Include visible imported procedures when an application overloads NAME."
  (let ((entries (jai-ts-mode-index-get name view)))
    (if (not (jai-ts-mode-index--view-p view)) entries
      (jai-ts-mode-index--overloads
       entries (gethash name (jai-ts-mode-index--base-imports (jai-ts-mode-index--view-base view)))))))

(defun jai-ts-mode-index-operator-views (node view)
  "Collect visible overloads across block, application and import scopes.
An unrelated application operator should not hide an imported one."
  (delq nil (list (jai-ts-mode-index-local-imports node) view
                  (and (jai-ts-mode-index--view-p view)
                       (jai-ts-mode-index--base-imports (jai-ts-mode-index--view-base view))))))

(defsubst jai-ts-mode-index--bucket-key (char)
  "Map CHAR to a case-insensitive bucket index in 0..128."
  (cond ((and (>= char ?A) (<= char ?Z)) (+ char 32))
        ((< char 128) char)
        (t 128)))

(defun jai-ts-mode-index--base-buckets-ensure (base)
  "Lazily partition BASE's unique visible names by lowercase first character."
  (or (jai-ts-mode-index--base-buckets base)
      (let ((buckets (make-vector 129 nil))
            (imports (jai-ts-mode-index--base-imports base))
            (public (jai-ts-mode-index--base-public base)))
        (maphash (lambda (name _)
                   (when (> (length name) 0)
                     (let ((idx (jai-ts-mode-index--bucket-key (aref name 0))))
                       (push name (aref buckets idx)))))
                 imports)
        (maphash (lambda (name _)
                   (when (and (> (length name) 0) (not (gethash name imports)))
                     (let ((idx (jai-ts-mode-index--bucket-key (aref name 0))))
                       (push name (aref buckets idx)))))
                 public)
        (dolist (op jai-ts-mode-index-read-operators)
          (when (or (gethash op imports) (gethash op public))
            (aset buckets ?o (delete op (aref buckets ?o)))))
        (setf (jai-ts-mode-index--base-buckets base) buckets))))

(defun jai-ts-mode-index--bucket-names (view first-char locals)
  "Return unique visible names in VIEW plus LOCALS matching FIRST-CHAR."
  (let* ((base (jai-ts-mode-index--view-base view))
         (buckets (jai-ts-mode-index--base-buckets-ensure base))
         (imports (jai-ts-mode-index--base-imports base))
         (public (jai-ts-mode-index--base-public base))
         (overlay (jai-ts-mode-index--view-overlay view))
         (key (jai-ts-mode-index--bucket-key first-char))
         (names (aref buckets key))
         removed)
    (when (> (hash-table-count overlay) 0)
      (maphash (lambda (name values)
                 (when (and (> (length name) 0)
                            (= (jai-ts-mode-index--bucket-key (aref name 0)) key)
                            (not (member name jai-ts-mode-index-read-operators)))
                   (cond ((not values) (setq removed t))
                         ((not (or (gethash name imports) (gethash name public)))
                          (push name names)))))
               overlay)
      (when removed
        (setq names (cl-remove-if-not (lambda (n) (gethash n overlay t)) names))))
    (dolist (local locals)
      (let ((name (car local)))
        (when (and (> (length name) 0)
                   (= (jai-ts-mode-index--bucket-key (aref name 0)) key)
                   (not (jai-ts-mode-index-get name view)))
          (push name names))))
    names))

(defun jai-ts-mode-index--add-locals (view locals names)
  "Prepend LOCALS absent from VIEW to NAMES."
  (dolist (local locals names)
    (unless (jai-ts-mode-index-get (car local) view)
      (push (car local) names))))

(defun jai-ts-mode-index--literal-matches (view locals literal)
  "Return matches for a single literal in `completion-regexp-list'.
An extended literal can narrow the previous result.  Keep one
result per immutable VIEW and always check LOCALS afresh.  Use the case
table's canonicalization map as the key for case-insensitive matches."
  (let* ((fold (if completion-ignore-case
                   (char-table-extra-slot (current-case-table) 1)
                 'sensitive))
         (last (jai-ts-mode-index--view-matches view))
         (narrow (and last fold (eq fold (car last))
                      (string-prefix-p (cadr last) literal)))
         (matches
          (if (and narrow (equal literal (cadr last))) (cddr last)
            (let ((found (all-completions
                          "" (if narrow (cddr last) (jai-ts-mode-index-names view)))))
              (setf (jai-ts-mode-index--view-matches view)
                    (cons fold (cons (substring-no-properties literal) found)))
              found))))
    ;; Frontends sort and splice the returned list destructively.
    (nconc (all-completions "" (jai-ts-mode-index--add-locals view locals nil))
           (copy-sequence matches))))

(defun jai-ts-mode-index--identifiers (view names)
  "Exclude subscript operators from NAMES without walking unrelated views."
  (dolist (op jai-ts-mode-index-read-operators names)
    (when (jai-ts-mode-index-get op view) (setq names (remove op names)))))

(defun jai-ts-mode-index-completion-table (view locals)
  "Return a completion table for VIEW and LOCALS, or nil if no names exist."
  (if (hash-table-p view)
      (jai-ts-mode-index--add-locals view locals (jai-ts-mode-index-names view))
    (let ((base (jai-ts-mode-index--view-base view)))
      ;; Verify that the overlay did not remove every name.
      (when (or locals
                (> (+ (hash-table-count (jai-ts-mode-index--base-imports base))
                      (hash-table-count (jai-ts-mode-index--base-public base)))
                   (hash-table-count (jai-ts-mode-index--view-overlay view)))
                (jai-ts-mode-index-names view))
        (lambda (string pred action)
          (cond
           ((or (eq action 'metadata) (eq (car-safe action) 'boundaries)) nil)
           ((not (zerop (length string)))
            (complete-with-action action (jai-ts-mode-index--bucket-names
                                          view (aref string 0) locals)
                                  string pred))
           ((and (eq action t) (not pred) (consp completion-regexp-list)
                 (null (cdr completion-regexp-list))
                 (stringp (car completion-regexp-list))
                 (let ((case-fold-search nil))
                   (string-match-p "\\`[A-Za-z_0-9]+\\'" (car completion-regexp-list))))
            (jai-ts-mode-index--literal-matches view locals (car completion-regexp-list)))
           (t
            (complete-with-action action (jai-ts-mode-index--add-locals
                                          view locals (jai-ts-mode-index-names view))
                                  string pred))))))))

(defun jai-ts-mode-index-names (view)
  "Return unique visible names.  Treat the returned list as read-only."
  (if (hash-table-p view) (jai-ts-mode-index--identifiers view (hash-table-keys view))
    (let* ((base (jai-ts-mode-index--view-base view))
           (public (jai-ts-mode-index--base-public base))
           (imports (jai-ts-mode-index--base-imports base))
           (overlay (jai-ts-mode-index--view-overlay view))
           (names (or (jai-ts-mode-index--base-names base)
                      (setf (jai-ts-mode-index--base-names base)
                            (let ((all (hash-table-keys imports)))
                              (maphash (lambda (name _)
                                         (unless (gethash name imports) (push name all)))
                                       public)
                              (dolist (op jai-ts-mode-index-read-operators all)
                                (when (or (gethash op imports) (gethash op public))
                                  (setq all (delete op all))))))))
           removed)
      (maphash (lambda (name values)
                 (cond ((not values) (setq removed t))
                       ((not (or (gethash name imports) (gethash name public)
                                 (member name jai-ts-mode-index-read-operators)))
                        (push name names))))
               overlay)
      (if removed (cl-remove-if-not (lambda (n) (gethash n overlay t)) names) names))))

(defun jai-ts-mode-index-visible (&optional namespace)
  "Return visible names as a flat table for callers requiring a hash table."
  (let ((view (jai-ts-mode-index-view namespace)))
    (if (hash-table-p view) view
      (let* ((base (jai-ts-mode-index--view-base view))
             (table (copy-hash-table (jai-ts-mode-index--base-imports base))))
        (when-let* ((mods (jai-ts-mode-index--base-modules base)))
          (puthash table mods jai-ts-mode-index--table-modules))
        (dolist (tier (list (jai-ts-mode-index--base-public base)
                            (jai-ts-mode-index--view-overlay view)))
          (maphash (lambda (name values)
                     (if values (puthash name values table) (remhash name table)))
                   tier))
        table))))

(defun jai-ts-mode-index--shadowing (entries others)
  "Include ordinary declarations that can mask import aliases."
  (let ((aliases (if (jai-ts-mode-index--base-p others)
                     (append (cl-loop for e in entries when (jai-ts-mode-entry-spec e)
                                      collect (jai-ts-mode-entry-name e))
                             (jai-ts-mode-index--base-aliases others))
                   (cl-loop for e in (append entries others)
                            when (jai-ts-mode-entry-spec e) collect (jai-ts-mode-entry-name e)))))
    (cl-loop for e in entries
             when (and (jai-ts-mode-entry-name e) (member (jai-ts-mode-entry-name e) aliases))
             collect (list (jai-ts-mode-entry-name e) (jai-ts-mode-entry-scope e)
                           (jai-ts-mode-entry-spec e)))))

(defvar jai-ts-mode-index--inside-views nil
  "Module-internal dependencies shared across callers in a reference search.")

(defun jai-ts-mode-index--namespace-deps (namespace)
  "Reuse a module's internal declarations across reference candidates.
Application and block imports still depend on the calling file.  Inside
a module, the root and declaring file in NAMESPACE determine visibility."
  (if (and jai-ts-mode-index--inside-views
           (eq (car-safe namespace) 'inside) (nth 1 namespace))
      (let* ((sdk (jai-ts-mode-index-sdk))
             (key (cons (and sdk (expand-file-name sdk)) namespace)))
        (or (gethash key jai-ts-mode-index--inside-views)
            (puthash key (jai-ts-mode-index--dependencies namespace)
                     jai-ts-mode-index--inside-views)))
    (jai-ts-mode-index--dependencies namespace)))

(defun jai-ts-mode-index-view (&optional namespace)
  "Return visible names.  Explicit navigation always validates disk state."
  (let* ((entries (if jai-ts-mode-index-typing (jai-ts-mode-index--current-source)
                    (jai-ts-mode-index--file buffer-file-name)))
         ;; Explicit lookups skip the typing shortcut.  Keep the validated
         ;; base within the same LRU budget as completion and Eldoc.
         (key (cond (jai-ts-mode-index-typing (jai-ts-mode-index--key))
                    ((and buffer-file-name (not namespace) (not jai-ts-mode-index--graph))
                     'navigation)))
         (old (and jai-ts-mode-index-typing key (cdr (assoc namespace jai-ts-mode-index--snapshots))))
         (valid (and old (equal key (nth 0 old))
                     (or (eq entries (nth 3 old))
                         (not (and (eq (car-safe namespace) 'inside) (null (nth 1 namespace)))))
                     (or (eq entries (nth 3 old))
                         (let ((others (if namespace (cdr (nth 2 old)) (nth 2 old))))
                           (equal (jai-ts-mode-index--shadowing entries others)
                                  (jai-ts-mode-index--shadowing (nth 3 old) others))))
                     (or (< (float-time) (nth 1 old))
                         (and (not namespace) (not noninteractive) (not (current-idle-time))
                              (progn (jai-ts-mode-index-warm) t)))))
         (deps (if valid (nth 2 old)
                 (jai-ts-mode-index-with-gc
                  (if (and key (null namespace)) (jai-ts-mode-index--base-for-buffer entries)
                    (jai-ts-mode-index--namespace-deps namespace)))))
         (table (cond (namespace (car deps))
                      ((and valid (eq entries (nth 3 old))) (nth 4 old))
                      (key (jai-ts-mode-index--file-view deps entries))
                      (t (jai-ts-mode-index--overlay deps entries)))))
    ;; A reference search can consume a base built or reused in its own
    ;; observation scope.  Include that base's imports in the outer check.
    (when (and jai-ts-mode-index--observed (not valid) (jai-ts-mode-index--base-p deps))
      (maphash (lambda (path version)
                 ;; An overlay may already have supplied a newer live edit.
                 (unless (gethash path jai-ts-mode-index--observed)
                   (puthash path version jai-ts-mode-index--observed)))
               (jai-ts-mode-index--base-versions deps)))
    (when key
      (when (and jai-ts-mode-index-typing (not jai-ts-mode-cache--transient))
        (if valid (cl-incf jai-ts-mode-index--snapshot-hits)
          (cl-incf jai-ts-mode-index--snapshot-misses)))
      (jai-ts-mode-cache-store
       namespace (list key (cond (valid (nth 1 old)) (namespace (+ 3 (float-time)))
                                 (t (jai-ts-mode-index--base-expires deps))) deps entries table)))
    table))

(defvar jai-ts-mode-index--open-query
  (treesit-query-compile
   'jai '((block (expression_statement (import) @open))
          (switch_case (expression_statement (import) @open)))))

(defvar-local jai-ts-mode-index--open-cache nil
  "Last procedure's import specs and block bounds, without parser nodes.")

(defun jai-ts-mode-index--block-imports (root)
  "Collect standalone imports once per ROOT, even during a reference scan."
  (let* ((beg (treesit-node-start root)) (end (treesit-node-end root))
         (key (list (buffer-chars-modified-tick) beg end)))
    (unless (equal key (car jai-ts-mode-index--open-cache))
      (let ((case-fold-search nil) imports)
        (when (save-excursion (goto-char beg) (search-forward "#import" end t))
          (dolist (import (treesit-query-capture root jai-ts-mode-index--open-query nil nil t))
            (when-let* ((spec (jai-ts-mode-source-directive import))
                        ((memq (car spec) '(module file dir)))
                        (block (treesit-node-parent (treesit-node-parent import)))
                        (start (jai-ts-mode--block-start block)))
              (push (list start (treesit-node-end block) spec) imports))))
        (setq jai-ts-mode-index--open-cache (cons key (nreverse imports)))))
    (cdr jai-ts-mode-index--open-cache)))

(defun jai-ts-mode-index-local-imports (node)
  "Return exports of standalone literal imports in blocks enclosing NODE.
Include outer procedures.  Key the snapshot by the actual specs so edits
inside a procedure cannot reuse the previous import's names."
  (when-let* ((root (jai-ts-mode--binding-root node))
              (imports (jai-ts-mode-index--block-imports root))
              (pos (treesit-node-start node))
              (specs (cl-loop for (beg end spec) in imports
                              when (and (<= beg pos) (< pos end)) collect spec)))
    (jai-ts-mode-index-view (cons 'open specs))))

(defun jai-ts-mode-index--cancel ()
  (when jai-ts-mode-index--timer
    (cancel-timer jai-ts-mode-index--timer)
    (setq jai-ts-mode-index--timer nil)))

(defun jai-ts-mode-index--on-display (_window)
  (when (eq (current-buffer) (window-buffer (selected-window)))
    (jai-ts-mode-index-warm)))

(defun jai-ts-mode-index-warm ()
  "Prime source data once when the selected buffer is idle.
Pending input interrupts the traversal.  Completed file scans remain cached."
  (when (and (not noninteractive) buffer-file-name)
    (jai-ts-mode-index--cancel)
    (add-hook 'window-buffer-change-functions #'jai-ts-mode-index--on-display nil t)
    (add-hook 'kill-buffer-hook #'jai-ts-mode-index--cancel nil t)
    (add-hook 'change-major-mode-hook #'jai-ts-mode-index--cancel nil t)
    (setq jai-ts-mode-index--timer
          (run-with-idle-timer
           0.5 nil
           (lambda (buffer)
             (when (and (buffer-live-p buffer) (eq buffer (window-buffer (selected-window))))
               (with-current-buffer buffer
                 (let ((jai-ts-mode-index-typing t))
                   (when (eq t (while-no-input
                                 (condition-case nil (jai-ts-mode-index-view) (file-error nil))))
                     (jai-ts-mode-index-warm))))))
           (current-buffer)))))

(defun jai-ts-mode-index-stop ()
  "Release the current buffer's editing snapshots and idle hooks."
  (jai-ts-mode-index--cancel)
  (remove-hook 'window-buffer-change-functions #'jai-ts-mode-index--on-display t)
  (remove-hook 'after-change-functions #'jai-ts-mode-index--changed t)
  (remove-hook 'kill-buffer-hook #'jai-ts-mode-index--cancel t)
  (remove-hook 'change-major-mode-hook #'jai-ts-mode-index--cancel t)
  (jai-ts-mode-cache-forget)
  (setq jai-ts-mode-index--current nil
        jai-ts-mode-index--locations nil jai-ts-mode-index--fingerprint nil
        jai-ts-mode-index--body nil
        jai-ts-mode-index--open-cache nil
        jai-ts-mode--bindings-cache nil))

(provide 'jai-ts-mode-index)
;;; jai-ts-mode-index.el ends here
