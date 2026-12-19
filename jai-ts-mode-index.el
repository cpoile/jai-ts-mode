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
  (cl-loop for command in '("jai" "jai-macos" "jai-linux")
           for exe = (executable-find command)
           when exe
           thereis (let ((root (expand-file-name "../" (file-name-directory
                                                        (file-truename exe)))))
                     (and (file-directory-p (expand-file-name "modules" root)) root))))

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

(defun jai-ts-mode-index-module-dirs (dir)
  "Search project modules before the installed Jai distribution."
  (let ((origin dir) roots)
    (while dir
      (push (expand-file-name "modules" dir) roots)
      (let ((parent (file-name-directory (directory-file-name dir))))
        (setq dir (unless (equal dir parent) parent))))
    (delete-dups
     (append (mapcar (lambda (path) (expand-file-name path origin))
                     jai-ts-mode-module-path)
             (nreverse roots)
             (when-let* ((root (or jai-ts-mode-jai-directory
                                   (jai-ts-mode-index--detect-directory))))
               (list (expand-file-name "modules" root)))))))

(defvar jai-ts-mode-index--observed nil
  "When building an application, record versions of imported files here.")
(defvar jai-ts-mode-index--imported nil
  "When building an application, record files reached via #import.")
(defvar jai-ts-mode-index--directories nil
  "Directory truename cache shared across one traversal.")
(defvar jai-ts-mode-index--module-dirs-cache nil
  "Module search directory cache shared across one traversal.")

(defun jai-ts-mode-index--readable-p (file)
  (and (file-regular-p file) (file-readable-p file)))

(defun jai-ts-mode-index-resolve (spec dir)
  "Resolve a source directive SPEC relative to DIR without running Jai."
  (pcase-let* ((`(,kind ,path) spec)
               (path (subst-char-in-string ?\\ ?/ path))
               (base (expand-file-name path dir))
               (files
                (pcase kind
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
                (unless (file-remote-p file)
                  (let ((file-name-handler-alist nil))
                    (or (jai-ts-mode-index--readable-p file)
                        ;; A new local module can supersede a fallback.
                        (when jai-ts-mode-index--observed
                          (puthash file :missing jai-ts-mode-index--observed)
                          nil)))))
              files)))

(defcustom jai-ts-mode-entry-file nil
  "Optional application entry file for reverse #load lookup.
Use an absolute local path for custom build layouts."
  :type '(choice (const :tag "Discover automatically" nil) file)
  :group 'jai-ts)

(defvar jai-ts-mode-index--source-version nil
  "Version shared by all declarations and fields from a single source scan.")

(cl-defstruct (jai-ts-mode-entry (:constructor jai-ts-mode-entry-create))
  name kind file pos line column summary scope spec using parameters result returns doc type module display
  (members :unknown) (version jai-ts-mode-index--source-version))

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

(defun jai-ts-mode-index--parameters (proc)
  "Return (NAME TEXT VARIADIC TYPE) records from PROC's direct parameters."
  (when-let* ((params (jai-ts-mode-index-child proc "named_parameters")))
    (cl-loop for param in (treesit-node-children params t)
             when (equal (treesit-node-type param) "parameter")
             collect (let ((type (treesit-node-child-by-field-name param "type")))
                       (list (treesit-node-text (treesit-node-child-by-field-name param "name") t)
                             (treesit-node-text param t)
                             (and (jai-ts-mode-index-child type "varargs_type") t)
                             (treesit-node-text type t))))))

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

(defun jai-ts-mode-index--entry-type (node id kind value)
  "Return the declared or inferred type of ID in NODE of KIND.
VALUE is the matching initializer, or :unknown outside a source scan."
  (or (and (not (equal kind "const_declaration"))
           (treesit-node-text (treesit-node-child-by-field-name node "type") t))
      (let ((v (if (eq value :unknown) (jai-ts-mode-index--initializer node id) value)))
        (or (when (equal kind "const_declaration")
              (pcase (treesit-node-type v)
                ((or "identifier" "member_expression" "unary_expression")
                 (treesit-node-text v t))
                ("directive_type" (treesit-node-text (jai-ts-mode-index-child v "types") t))
                (_ (treesit-node-text (treesit-node-child-by-field-name node "type") t))))
            (when (member (treesit-node-type v) '("struct_literal" "cast_expression"))
              (treesit-node-text (treesit-node-child-by-field-name v "type") t))))))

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
           (summary (if (not jai-ts-mode-index--line)
                        (buffer-substring-no-properties bol eol)
                      (when (or (not jai-ts-mode-index--summary)
                                (/= bol (car jai-ts-mode-index--line)))
                        (setq jai-ts-mode-index--summary (buffer-substring-no-properties bol eol)))
                      jai-ts-mode-index--summary))
           (line (jai-ts-mode-index--line-number))
           (column (- (point) bol))
           (display (when (and id (not proc))
                      (let* ((start (treesit-node-start node))
                             (end (min (treesit-node-end node) eol (+ 240 start))))
                        (string-trim (if (and (= bol start) (= end eol)) summary
                                       (buffer-substring-no-properties start end))))))
           (type (unless (or proc (equal kind "struct_declaration"))
                   (jai-ts-mode-index--entry-type node id kind value)))
           (parameters (and proc (jai-ts-mode-index--parameters proc)))
           (returns (when result
                      (cl-loop for part in (treesit-node-children result t)
                               for rtype = (pcase (treesit-node-type part)
                                             ("types" part)
                                             ("named_return"
                                              (treesit-node-child-by-field-name part "type")))
                               when rtype collect (treesit-node-text rtype t))))
           (result-text (and result (treesit-node-text result t)))
           (doc (jai-ts-mode-index--doc node)))
      ;; Publish atomically with `line' last so an interrupt never leaves
      ;; a partially hydrated entry marked as complete.
      (let ((inhibit-quit t))
        (setf (jai-ts-mode-entry-column entry) column
              (jai-ts-mode-entry-summary entry) summary
              (jai-ts-mode-entry-display entry) display
              (jai-ts-mode-entry-type entry) type
              (jai-ts-mode-entry-parameters entry) parameters
              (jai-ts-mode-entry-returns entry) returns
              (jai-ts-mode-entry-result entry) result-text
              (jai-ts-mode-entry-doc entry) doc
              (jai-ts-mode-entry-line entry) line))
      entry)))

(defconst jai-ts-mode-index--kinds
  '("procedure_declaration" "struct_declaration" "enum_declaration"
    "const_declaration" "variable_declaration" "import")
  "Canonical kind strings shared across declaration records.")

(defun jai-ts-mode-index--intern-kind (kind)
  "Return a shared string for standard declaration KIND."
  (or (car (member kind jai-ts-mode-index--kinds)) kind))

(cl-defun jai-ts-mode-index--entry (node id file scope &optional spec using (value :unknown) light)
  (let* ((target (or id node))
         (entry (jai-ts-mode-entry-create
                 :name (and id (treesit-node-text id t))
                 :kind (if spec "import" (jai-ts-mode-index--intern-kind (treesit-node-type node)))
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
                         (equal (treesit-node-text at t) name)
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
                       (equal (treesit-node-text at t) (cadr spec))
                       (equal (treesit-node-type (treesit-node-parent at)) "using_statement"))
              (jai-ts-mode-index--populate-entry entry at nil :unknown)))
           (t
            (let ((decl (and at (or (treesit-parent-until at (rx bos "import" eos) t) at))))
              (when (and decl (equal (treesit-node-type decl) kind))
                (jai-ts-mode-index--populate-entry entry decl nil :unknown))))))))))

(defun jai-ts-mode-index--in-buffer (buffer function)
  "Call FUNCTION on BUFFER's full text with a Jai parser.
For other modes, parse a temporary copy without changing BUFFER."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (if (treesit-parser-list nil 'jai)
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

(defun jai-ts-mode-index-hydrate-entries (entries &optional verify)
  "Return hydrated ENTRIES, omitting unavailable details.
With VERIFY, also validate previously hydrated entries for deferred hints."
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
    (if (or pending verify)
        ;; Consecutive overloads commonly share one source.
        (let (checked (current t))
          (seq-filter
           (lambda (e)
             (when (and e (numberp (jai-ts-mode-entry-line e)))
               (when (and verify (not (eq checked (jai-ts-mode-entry-version e))))
                 (setq checked (jai-ts-mode-entry-version e)
                       current (jai-ts-mode-index--entry-current-p e)))
               current))
           entries))
      entries)))

(defun jai-ts-mode-index-using (node)
  "Return the only/except filter on a using statement or t for all names."
  (or (when-let* ((prefix (jai-ts-mode-index-child node "using_prefix")))
        (cl-loop for n in (treesit-node-children prefix t)
                 unless (treesit-node-check n 'extra) collect (treesit-node-text n t)))
      t))

(defun jai-ts-mode-index--scan (file &optional parser light)
  "Collect declarations in source order, retaining no parser nodes.
When LIGHT is non-nil, omit detail fields and hydrate them on demand."
  (save-restriction
    (widen)
    (let ((jai-ts-mode-index--line (unless light (cons (point-min) 1)))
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
                   ((or "static_if_statement" "static_if_case_statement" "switch_case"
                        "block" "expression_statement")
                    (walk-children node scope using))
                   ("using_statement"
                    (walk-children node scope (jai-ts-mode-index-using node)))
                   ("identifier"
                    (when (and using (equal (treesit-node-type parent) "using_statement"))
                      (push (jai-ts-mode-index--entry node nil file scope
                                                      (list 'using (treesit-node-text node t))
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
                    (when-let* ((id (treesit-node-child-by-field-name node "name"))
                                ((equal (treesit-node-type id) "identifier")))
                      (push (jai-ts-mode-index--entry node id file scope nil using nil light)
                            entries))))))))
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

(defun jai-ts-mode-index--buffer-table ()
  "Map visited file names to live buffers for one validation pass.
Preserve `get-file-buffer' precedence (first match wins).  Return nil
on case-insensitive systems so `get-file-buffer' handles casing."
  (unless (memq system-type '(windows-nt ms-dos cygwin))
    (let ((table (make-hash-table :test #'equal)))
      (dolist (buf (buffer-list))
        (when-let* ((file (buffer-file-name buf)))
          (unless (gethash file table)
            (puthash file buf table))))
      table)))

(defun jai-ts-mode-index--disk-version (file &optional visit-target)
  "Return FILE's disk identity, optionally honoring a visited symlink target."
  (let* ((file-name-handler-alist
          (if (or (null file-name-handler-alist) (not (file-remote-p file)))
              nil file-name-handler-alist))
         (attrs (file-attributes file))
         (target (and attrs (stringp (file-attribute-type attrs))
                      (file-truename file))))
    (if-let* ((buf (and target visit-target (find-buffer-visiting target))))
        (with-current-buffer buf (cons buf (buffer-chars-modified-tick)))
      (when-let* ((actual (if target (file-attributes target) attrs)))
        (list (file-attribute-modification-time actual)
              (file-attribute-size actual)
              (file-attribute-modes actual)
              (file-attribute-status-change-time actual)
              target)))))

(defun jai-ts-mode-index--version (file &optional now buffers)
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
  (if-let* ((buf (if buffers (gethash file buffers) (get-file-buffer file))))
      (with-current-buffer buf (cons buf (buffer-chars-modified-tick)))
    (jai-ts-mode-index--disk-version file t)))

(defconst jai-ts-mode-index--fast-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (modify-syntax-entry ?_ "w" table)
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23n" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?\^m "> b" table)
    table)
  "Minimal Jai syntax table for fast top-level scanning of unopened files.")

(defconst jai-ts-mode-index--fast-keywords
  '("using" "if" "ifx" "for" "while" "defer" "return"
    "struct" "enum" "enum_flags" "union" "case" "else"
    "inline" "no_inline" "true" "false" "null")
  "Keywords that cannot start an identifier declaration.")

(defsubst jai-ts-mode-index--fast-ws ()
  (forward-comment (point-max)))

(defsubst jai-ts-mode-index--fast-balanced (limit)
  (let ((end (condition-case nil (scan-lists (point) 1 0) (scan-error nil))))
    (unless (and end (<= end limit))
      (throw 'jai-fast-fallback :fallback))
    (goto-char end)))

(defun jai-ts-mode-index--fast-string (limit)
  "Read a double-quoted literal at point within LIMIT, or fall back."
  (unless (eq (char-after) ?\") (throw 'jai-fast-fallback :fallback))
  (let ((start (point))
        (end (condition-case nil (scan-sexps (point) 1) (scan-error nil))))
    (unless (and end (<= end limit) (> (- end start) 2))
      (throw 'jai-fast-fallback :fallback))
    (goto-char end)
    (buffer-substring-no-properties (1+ start) (1- end))))

(defun jai-ts-mode-index--fast-skip-notes (limit)
  "Skip trailing `@Note` annotations within LIMIT."
  (while (progn (jai-ts-mode-index--fast-ws)
                (and (< (point) limit) (eq (char-after) ?@)))
    (forward-char 1)
    (let ((start (point)))
      (skip-chars-forward "A-Za-z0-9_")
      (when (= start (point))
        (if (eq (char-after) ?\()
            (jai-ts-mode-index--fast-balanced limit)
          (throw 'jai-fast-fallback :fallback)))
      (when (and (< (point) limit) (eq (char-after) ?\())
        (jai-ts-mode-index--fast-balanced limit)))))

(defun jai-ts-mode-index--fast-skip-stmt (limit &optional check-colon)
  "Skip expression/type up to `;` at nesting depth 0 within LIMIT.
When CHECK-COLON is non-nil, return `colon' if a top-level `:' appears
before `=', or `var' otherwise."
  (let ((saw-eq nil) (result 'var))
    (while (progn
             (jai-ts-mode-index--fast-ws)
             (when (>= (point) limit) (throw 'jai-fast-fallback :fallback))
             (let ((c (char-after)))
               (cond
                ((eq c ?\;) (forward-char 1) nil)
                ((memq c '(?\( ?\[)) (jai-ts-mode-index--fast-balanced limit) t)
                ((eq c ?\{)
                 (if (eq result 'colon)
                     (throw 'jai-fast-fallback :fallback)
                   (jai-ts-mode-index--fast-balanced limit)
                   (jai-ts-mode-index--fast-ws)
                   ;; A `}'-terminated literal/procedure can omit `;' in Jai;
                   ;; only continue if `;' follows directly, otherwise fall back.
                   (if (and (< (point) limit) (eq (char-after) ?\;))
                       (progn (forward-char 1) nil)
                     (throw 'jai-fast-fallback :fallback))))
                ((eq c ?\")
                 (let ((end (condition-case nil (scan-sexps (point) 1) (scan-error nil))))
                   (unless (and end (<= end limit)) (throw 'jai-fast-fallback :fallback))
                   (goto-char end))
                 t)
                ((memq c '(?\) ?\] ?\})) (throw 'jai-fast-fallback :fallback))
                ((and check-colon (not saw-eq) (eq c ?=))
                 (setq saw-eq t) (forward-char 1) t)
                ((and check-colon (not saw-eq) (eq c ?:))
                 (setq result 'colon) (forward-char 1) t)
                (t
                 (if (zerop (skip-chars-forward
                             (if (and check-colon (not saw-eq)) "^;()[]{}\"/=:" "^;()[]{}\"/")
                             limit))
                     (if (and (eq (char-after) ?/)
                              (memq (char-after (1+ (point))) '(?/ ?*)))
                         t
                       (forward-char 1) t)
                   t))))))
    result))

(defun jai-ts-mode-index--fast-import (limit)
  "Parse `#load' or `#import' at point within LIMIT.  Return (KIND PATH) or nil."
  (cond
   ((looking-at "#load\\_>")
    (goto-char (match-end 0))
    (jai-ts-mode-index--fast-ws)
    (let ((path (jai-ts-mode-index--fast-string limit)))
      (jai-ts-mode-index--fast-ws)
      (unless (eq (char-after) ?\;) (throw 'jai-fast-fallback :fallback))
      (forward-char 1)
      (list 'load path)))
   ((looking-at "#import\\_>")
    (goto-char (match-end 0))
    (let (mods)
      (while (progn (jai-ts-mode-index--fast-ws) (eq (char-after) ?,))
        (forward-char 1)
        (jai-ts-mode-index--fast-ws)
        (let ((ms (point)))
          (skip-chars-forward "A-Za-z0-9_")
          (when (= ms (point)) (throw 'jai-fast-fallback :fallback))
          (push (buffer-substring-no-properties ms (point)) mods)))
      (jai-ts-mode-index--fast-ws)
      (let ((path (jai-ts-mode-index--fast-string limit))
            (kind (cond ((member "string" mods) nil)
                        ((member "file" mods) 'file)
                        ((member "dir" mods) 'dir)
                        (t 'module))))
        (jai-ts-mode-index--fast-ws)
        (when (eq (char-after) ?\()
          (jai-ts-mode-index--fast-balanced limit)
          (jai-ts-mode-index--fast-ws))
        (when (eq (char-after) ?\()
          (jai-ts-mode-index--fast-balanced limit)
          (jai-ts-mode-index--fast-ws))
        (unless (eq (char-after) ?\;) (throw 'jai-fast-fallback :fallback))
        (forward-char 1)
        (when kind (list kind path)))))
   (t (throw 'jai-fast-fallback :fallback))))

(defun jai-ts-mode-index--fast-skip-proc (limit)
  "After procedure `(params)', skip returns, directives, notes and body."
  (let ((header-start (point)) (done nil))
    (while (not done)
      (jai-ts-mode-index--fast-ws)
      (when (>= (point) limit) (throw 'jai-fast-fallback :fallback))
      (let ((c (char-after)))
        (cond
         ((eq c ?\{)
          ;; Reject inline aggregate return types whose `{' precedes the body.
          (when (> (point) header-start)
            (let ((brace-pos (point)))
              (save-excursion
                (goto-char header-start)
                (when (re-search-forward
                       "\\_<\\(?:struct\\|enum\\|enum_flags\\|union\\)\\_>"
                       brace-pos t)
                  (throw 'jai-fast-fallback :fallback)))))
          (jai-ts-mode-index--fast-balanced limit)
          (jai-ts-mode-index--fast-skip-notes limit)
          (when (and (< (point) limit) (eq (char-after) ?\;)) (forward-char 1))
          (setq done t))
         ((eq c ?\;)
          (forward-char 1)
          (setq done t))
         ((memq c '(?\( ?\[))
          (jai-ts-mode-index--fast-balanced limit))
         ((eq c ?\")
          (let ((end (condition-case nil (scan-sexps (point) 1) (scan-error nil))))
            (unless (and end (<= end limit)) (throw 'jai-fast-fallback :fallback))
            (goto-char end)))
         ((eq c ?#)
          (if (looking-at "#\\(?:modify\\|body_text\\|run\\|type\\)\\_>")
              (throw 'jai-fast-fallback :fallback)
            (forward-char 1)
            (skip-chars-forward "A-Za-z0-9_")))
         ((memq c '(?\) ?\] ?\}))
          (throw 'jai-fast-fallback :fallback))
         (t
          (if (zerop (skip-chars-forward "^;{}()[]\"#/" limit))
              (if (and (eq (char-after) ?/)
                       (memq (char-after (1+ (point))) '(?/ ?*)))
                  nil
                (forward-char 1)))))))))

(defun jai-ts-mode-index--fast-proc-from-params (limit)
  "Validate and skip a procedure declaration starting at `(' within LIMIT."
  (let* ((pstart (point))
         (after-paren (condition-case nil (scan-lists pstart 1 0)
                        (scan-error nil))))
    (unless (and after-paren (<= after-paren limit))
      (throw 'jai-fast-fallback :fallback))
    (when (save-excursion
            (goto-char (1+ pstart))
            (jai-ts-mode-index--fast-ws)
            (< (point) (1- after-paren)))
      (save-excursion
        (goto-char (1+ pstart))
        (unless (re-search-forward "[:=]" (1- after-paren) t)
          (throw 'jai-fast-fallback :fallback))))
    (goto-char after-paren)
    (jai-ts-mode-index--fast-ws)
    (let ((next (char-after)))
      (unless (or (eq next ?\{)
                  (and (eq next ?-) (eq (char-after (1+ (point))) ?>))
                  (and (eq next ?#)
                       (looking-at "#\\(?:foreign\\|intrinsic\\|c_call\\|compiler\\|no_context\\|deprecated\\|expand\\|symmetric\\|elsewhere\\|runtime_support\\|must\\|dump\\)\\_>")))
        (throw 'jai-fast-fallback :fallback)))
    (jai-ts-mode-index--fast-skip-proc limit)))

(defun jai-ts-mode-index--fast-skip-aggregate (limit)
  "After `struct', `union' or `enum', skip header, `{...}' body and notes."
  (let ((done nil))
    (while (not done)
      (jai-ts-mode-index--fast-ws)
      (when (>= (point) limit) (throw 'jai-fast-fallback :fallback))
      (let ((c (char-after)))
        (cond
         ((eq c ?\{)
          (jai-ts-mode-index--fast-balanced limit)
          (jai-ts-mode-index--fast-skip-notes limit)
          (when (and (< (point) limit) (eq (char-after) ?\;)) (forward-char 1))
          (setq done t))
         ((memq c '(?\( ?\[))
          (jai-ts-mode-index--fast-balanced limit))
         ((eq c ?#)
          (if (looking-at "#\\(?:modify\\|body_text\\)\\_>")
              (throw 'jai-fast-fallback :fallback)
            (forward-char 1)
            (skip-chars-forward "A-Za-z0-9_")))
         ((memq c '(?\; ?\) ?\] ?\} ?\" ?= ?:))
          (throw 'jai-fast-fallback :fallback))
         (t
          (if (zerop (skip-chars-forward "^;{}()[]\"#/=:" limit))
              (if (and (eq (char-after) ?/)
                       (memq (char-after (1+ (point))) '(?/ ?*)))
                  nil
                (forward-char 1)))))))))

(defun jai-ts-mode-index--fast-using-prefix (limit)
  "Parse optional `,only(...)' or `,except(...)' after `using'."
  (jai-ts-mode-index--fast-ws)
  (if (not (eq (char-after) ?,)) t
    (forward-char 1)
    (jai-ts-mode-index--fast-ws)
    (unless (looking-at "\\(only\\|except\\)\\_>") (throw 'jai-fast-fallback :fallback))
    (let ((mode (match-string-no-properties 1)) items)
      (goto-char (match-end 0))
      (jai-ts-mode-index--fast-ws)
      (unless (eq (char-after) ?\() (throw 'jai-fast-fallback :fallback))
      (let ((end (condition-case nil (scan-lists (point) 1 0) (scan-error nil))))
        (unless (and end (<= end limit)) (throw 'jai-fast-fallback :fallback))
        (forward-char 1)
        (let ((inner-end (1- end)))
          (while (progn (jai-ts-mode-index--fast-ws) (< (point) inner-end))
            (let ((is (point)))
              (skip-chars-forward "A-Za-z0-9_")
              (when (= is (point)) (throw 'jai-fast-fallback :fallback))
              (push (buffer-substring-no-properties is (point)) items))
            (jai-ts-mode-index--fast-ws)
            (when (and (< (point) inner-end) (eq (char-after) ?,))
              (forward-char 1))))
        (goto-char end))
      (cons mode (nreverse items)))))

(defun jai-ts-mode-index--fast-decl (file limit scope using entries-cell)
  "Scan a single top-level declaration or import at point."
  (let ((c (char-after)))
    (cond
     ((eq c ?#)
      (if (looking-at "#\\(?:load\\|import\\)\\_>")
          (let* ((pos (point))
                 (spec (jai-ts-mode-index--fast-import limit)))
            (when spec
              (push (jai-ts-mode-entry-create
                     :name nil :kind "import" :file file :pos pos
                     :line :unknown :scope scope :spec spec :using using)
                    (car entries-cell))))
        (throw 'jai-fast-fallback :fallback)))
     ((or (and (>= c ?a) (<= c ?z))
          (and (>= c ?A) (<= c ?Z))
          (eq c ?_))
      (let ((id-start (point)))
        (skip-chars-forward "A-Za-z0-9_")
        (let ((name (buffer-substring-no-properties id-start (point))))
          (when (member name jai-ts-mode-index--fast-keywords)
            (throw 'jai-fast-fallback :fallback))
          (jai-ts-mode-index--fast-ws)
          (cond
           ((and using (eq (char-after) ?\;))
            (forward-char 1)
            (push (jai-ts-mode-entry-create
                   :name nil :kind "import" :file file :pos id-start
                   :line :unknown :scope scope :spec (list 'using name) :using using)
                  (car entries-cell)))
           ((not (eq (char-after) ?:))
            (throw 'jai-fast-fallback :fallback))
           (t
            (forward-char 1)
            (if (eq (char-after) ?:)
                ;; `::` constant / proc / struct / union / enum / import alias
                (progn
                  (forward-char 1)
                  (jai-ts-mode-index--fast-ws)
                  (let ((c2 (char-after)))
                    (cond
                     ((eq c2 ?\()
                      (jai-ts-mode-index--fast-proc-from-params limit)
                      (push (jai-ts-mode-entry-create
                             :name name :kind "procedure_declaration" :file file :pos id-start
                             :line :unknown :scope scope :spec nil :using using)
                            (car entries-cell)))
                     ((and (eq c2 ?s) (looking-at "struct\\_>"))
                      (goto-char (match-end 0))
                      (jai-ts-mode-index--fast-skip-aggregate limit)
                      (push (jai-ts-mode-entry-create
                             :name name :kind "struct_declaration" :file file :pos id-start
                             :line :unknown :scope scope :spec nil :using using)
                            (car entries-cell)))
                     ((and (eq c2 ?u) (looking-at "union\\_>"))
                      (goto-char (match-end 0))
                      (jai-ts-mode-index--fast-skip-aggregate limit)
                      (push (jai-ts-mode-entry-create
                             :name name :kind "struct_declaration" :file file :pos id-start
                             :line :unknown :scope scope :spec nil :using using)
                            (car entries-cell)))
                     ((and (eq c2 ?e) (looking-at "enum\\(?:_flags\\)?\\_>"))
                      (goto-char (match-end 0))
                      (jai-ts-mode-index--fast-skip-aggregate limit)
                      (push (jai-ts-mode-entry-create
                             :name name :kind "enum_declaration" :file file :pos id-start
                             :line :unknown :scope scope :spec nil :using using)
                            (car entries-cell)))
                     ((and (memq c2 '(?i ?n)) (looking-at "\\(?:inline\\|no_inline\\)\\_>"))
                      (goto-char (match-end 0))
                      (jai-ts-mode-index--fast-ws)
                      (unless (eq (char-after) ?\() (throw 'jai-fast-fallback :fallback))
                      (jai-ts-mode-index--fast-proc-from-params limit)
                      (push (jai-ts-mode-entry-create
                             :name name :kind "procedure_declaration" :file file :pos id-start
                             :line :unknown :scope scope :spec nil :using using)
                            (car entries-cell)))
                     ((eq c2 ?#)
                      (cond
                       ((looking-at "#import\\_>")
                        (let ((spec (jai-ts-mode-index--fast-import limit)))
                          (push (jai-ts-mode-entry-create
                                 :name name :kind (if spec "import" "const_declaration")
                                 :file file :pos id-start
                                 :line :unknown :scope scope :spec spec :using using)
                                (car entries-cell))))
                       ((looking-at "#type\\_>")
                        (let ((rhs-start (point)))
                          (jai-ts-mode-index--fast-skip-stmt limit)
                          (let ((rhs-end (point)))
                            (save-excursion
                              (goto-char rhs-start)
                              (when (re-search-forward
                                     "\\(?:\n\\|\\_<\\(?:struct\\|enum\\|enum_flags\\|union\\)\\_>\\)"
                                     rhs-end t)
                                (throw 'jai-fast-fallback :fallback)))))
                        (push (jai-ts-mode-entry-create
                               :name name :kind "const_declaration" :file file :pos id-start
                               :line :unknown :scope scope :spec nil :using using)
                              (car entries-cell)))
                       (t (throw 'jai-fast-fallback :fallback))))
                     (t
                      (let ((rhs-start (point)))
                        (jai-ts-mode-index--fast-skip-stmt limit)
                        (let ((rhs-end (point)))
                          (save-excursion
                            (goto-char rhs-start)
                            (when (re-search-forward
                                   "\\(?:#import\\|#load\\|=>\\|\\_<\\(?:struct\\|enum\\|enum_flags\\|union\\)\\_>\\)"
                                   rhs-end t)
                              (throw 'jai-fast-fallback :fallback))))
                        (push (jai-ts-mode-entry-create
                               :name name :kind "const_declaration" :file file :pos id-start
                               :line :unknown :scope scope :spec nil :using using)
                              (car entries-cell)))))))
              ;; `:` or `:=` or typed constant `x : T : v;`
              (let* ((rhs-start (point))
                     (form (jai-ts-mode-index--fast-skip-stmt limit t))
                     (rhs-end (point)))
                (save-excursion
                  (goto-char rhs-start)
                  (when (or (re-search-forward
                             "\\(?:#import\\|#load\\|\\_<\\(?:struct\\|enum\\|enum_flags\\|union\\)\\_>\\)"
                             rhs-end t)
                            (and (eq form 'colon)
                                 (progn (goto-char rhs-start)
                                        (search-forward "->" rhs-end t))))
                    (throw 'jai-fast-fallback :fallback)))
                (push (jai-ts-mode-entry-create
                       :name name
                       :kind (if (eq form 'colon) "const_declaration" "variable_declaration")
                       :file file :pos id-start
                       :line :unknown :scope scope :spec nil :using using)
                      (car entries-cell)))))))))
     (t (throw 'jai-fast-fallback :fallback)))))

(defun jai-ts-mode-index--fast-static-if (file limit scope entries-cell)
  "Scan `#if cond { ... } [else [#if cond] { ... }]' within LIMIT."
  (let ((cond-start (point)) (found-brace nil))
    (while (not found-brace)
      (jai-ts-mode-index--fast-ws)
      (when (>= (point) limit) (throw 'jai-fast-fallback :fallback))
      (let ((c (char-after)))
        (cond
         ((eq c ?\{)
          ;; Reject struct literals `.{' and single-statement consequences.
          (when (eq (char-before) ?.) (throw 'jai-fast-fallback :fallback))
          (let ((brace-pos (point)))
            (save-excursion
              (goto-char cond-start)
              (when (re-search-forward
                     "\\_<\\(?:then\\|if\\|ifx\\|for\\|while\\|defer\\|case\\|struct\\|enum\\|enum_flags\\|union\\|using\\)\\_>"
                     brace-pos t)
                (throw 'jai-fast-fallback :fallback))))
          (setq found-brace t))
         ((memq c '(?\; ?\} ?\) ?\] ?: ?#)) (throw 'jai-fast-fallback :fallback))
         ((memq c '(?\( ?\[)) (jai-ts-mode-index--fast-balanced limit))
         ((eq c ?\") (jai-ts-mode-index--fast-string limit))
         (t
          (if (zerop (skip-chars-forward "^;{}()[]\"/:#" limit))
              (if (and (eq (char-after) ?/)
                       (memq (char-after (1+ (point))) '(?/ ?*)))
                  nil
                (forward-char 1)))))))
    (let ((block-end (condition-case nil (scan-lists (point) 1 0) (scan-error nil))))
      (unless (and block-end (<= block-end limit)) (throw 'jai-fast-fallback :fallback))
      (forward-char 1)
      (jai-ts-mode-index--fast-range file (1- block-end) scope entries-cell)
      (goto-char block-end))
    (jai-ts-mode-index--fast-ws)
    (when (and (< (point) limit) (eq (char-after) ?e) (looking-at "else\\_>"))
      (goto-char (match-end 0))
      (jai-ts-mode-index--fast-ws)
      (cond
       ((eq (char-after) ?\{)
        (let ((block-end (condition-case nil (scan-lists (point) 1 0) (scan-error nil))))
          (unless (and block-end (<= block-end limit)) (throw 'jai-fast-fallback :fallback))
          (forward-char 1)
          (jai-ts-mode-index--fast-range file (1- block-end) scope entries-cell)
          (goto-char block-end)))
       ((and (eq (char-after) ?#) (looking-at "#if\\_>"))
        (goto-char (match-end 0))
        (jai-ts-mode-index--fast-static-if file limit scope entries-cell))
       (t (throw 'jai-fast-fallback :fallback))))))

(defun jai-ts-mode-index--fast-range (file limit scope entries-cell)
  "Scan top-level statements up to LIMIT with visibility SCOPE."
  (while (progn (jai-ts-mode-index--fast-ws) (< (point) limit))
    (let ((c (char-after)))
      (cond
       ((eq c ?\;) (forward-char 1))
       ((eq c ?\{)
        (let ((block-end (condition-case nil (scan-lists (point) 1 0) (scan-error nil))))
          (unless (and block-end (<= block-end limit)) (throw 'jai-fast-fallback :fallback))
          (forward-char 1)
          (jai-ts-mode-index--fast-range file (1- block-end) scope entries-cell)
          (goto-char block-end)))
       ((eq c ?#)
        (cond
         ((looking-at "#scope_\\(file\\|module\\|export\\)\\_>")
          (let ((s (match-string-no-properties 1)))
            (goto-char (match-end 0))
            (setq scope (cond ((equal s "file") 'file)
                              ((equal s "module") 'module)
                              (t 'export)))
            (jai-ts-mode-index--fast-ws)
            (when (and (< (point) limit) (eq (char-after) ?\;)) (forward-char 1))))
         ((looking-at "#\\(?:load\\|import\\)\\_>")
          (jai-ts-mode-index--fast-decl file limit scope nil entries-cell))
         ((looking-at "#if\\_>")
          (goto-char (match-end 0))
          (jai-ts-mode-index--fast-static-if file limit scope entries-cell))
         ((looking-at "#assert\\_>")
          (goto-char (match-end 0))
          (jai-ts-mode-index--fast-skip-stmt limit))
         ((looking-at "#module_parameters\\_>")
          (goto-char (match-end 0))
          (jai-ts-mode-index--fast-ws)
          (when (eq (char-after) ?\()
            (jai-ts-mode-index--fast-balanced limit)
            (jai-ts-mode-index--fast-ws))
          (when (eq (char-after) ?\()
            (jai-ts-mode-index--fast-balanced limit)
            (jai-ts-mode-index--fast-ws))
          (unless (eq (char-after) ?\;) (throw 'jai-fast-fallback :fallback))
          (forward-char 1))
         (t (throw 'jai-fast-fallback :fallback))))
       ((and (eq c ?u) (looking-at "using\\_>"))
        (goto-char (match-end 0))
        (let ((filter (jai-ts-mode-index--fast-using-prefix limit)))
          (jai-ts-mode-index--fast-ws)
          (jai-ts-mode-index--fast-decl file limit scope filter entries-cell)))
       (t
        (jai-ts-mode-index--fast-decl file limit scope nil entries-cell))))))

(defun jai-ts-mode-index--fast-scan (file)
  "Scan top-level declarations in the current buffer without Tree-sitter.
Return a list of lightweight entries, or `:fallback' if any construct
requires full Tree-sitter parsing."
  (save-match-data
    (let ((case-fold-search nil))
      (with-syntax-table jai-ts-mode-index--fast-syntax-table
        (save-restriction
          (widen)
          (goto-char (point-min))
          (if (re-search-forward "#\\(?:string\\|asm\\)\\_>" nil t)
              :fallback
            (goto-char (point-min))
            (let ((cell (list nil)))
              (if (eq 'ok (catch 'jai-fast-fallback
                            (jai-ts-mode-index--fast-range file (point-max) 'export cell)
                            'ok))
                  (nreverse (car cell))
                :fallback))))))))

(defvar jai-ts-mode-index--scratch nil
  "Vector [READ-BUF TS-BUF TS-PARSER] lazily populated for scanning unopened files.")

(defmacro jai-ts-mode-index--with-scratch (&rest body)
  "Reuse hidden scratch buffers and parser lazily across BODY."
  (declare (indent 0) (debug t))
  (let ((owned (make-symbol "owned"))
        (state (make-symbol "state")))
    `(let* ((,owned (not jai-ts-mode-index--scratch))
            (,state (if ,owned (vector nil nil nil) jai-ts-mode-index--scratch))
            (jai-ts-mode-index--scratch ,state))
       (unwind-protect
           (progn ,@body)
         (when ,owned
           (when (buffer-live-p (aref ,state 0)) (kill-buffer (aref ,state 0)))
           (when (buffer-live-p (aref ,state 1)) (kill-buffer (aref ,state 1))))))))

(defun jai-ts-mode-index--scan-disk (file)
  "Read and scan unopened FILE, using Tree-sitter only on fallback."
  (let ((file-name-handler-alist
         (if (or (null file-name-handler-alist) (not (file-remote-p file)))
             nil file-name-handler-alist)))
    (if-let* ((state jai-ts-mode-index--scratch))
        (progn
          (unless (buffer-live-p (aref state 0))
            (aset state 0 (generate-new-buffer " *jai-ts-scan*" t)))
          (let ((read-buf (aref state 0))
                (jai-ts-mode-index--scratch nil))
            (with-current-buffer read-buf
              (erase-buffer)
              (insert-file-contents file)
              (let ((fast (jai-ts-mode-index--fast-scan file)))
                (if (not (eq fast :fallback))
                    fast
                  (unless (and (buffer-live-p (aref state 1)) (aref state 2))
                    (when (buffer-live-p (aref state 1)) (kill-buffer (aref state 1)))
                    (aset state 1 nil)
                    (aset state 2 nil)
                    (let ((ts-buf (generate-new-buffer " *jai-ts-index*" t)))
                      (aset state 1 ts-buf)
                      (aset state 2 (with-current-buffer ts-buf (treesit-parser-create 'jai)))))
                  (let ((ts-buf (aref state 1)) (parser (aref state 2)))
                    (with-current-buffer ts-buf
                      (erase-buffer)
                      (insert-buffer-substring read-buf)
                      (jai-ts-mode-index--scan file parser t))))))))
      (with-temp-buffer
        (insert-file-contents file)
        (let ((fast (jai-ts-mode-index--fast-scan file)))
          (if (not (eq fast :fallback))
              fast
            (jai-ts-mode-index--scan file (treesit-parser-create 'jai) t)))))))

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
  "Read only candidate loaders on a cold reverse lookup."
  (let ((key (jai-ts-mode-index--version file))
        (old (gethash file jai-ts-mode-index--edges)))
    (unless (equal key (car old))
      (let ((loads
             (when (or (bufferp (car key))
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
         (stops (list "/" (expand-file-name "~/")
                      (expand-file-name temporary-file-directory)))
         parents)
    (dotimes (_ 5)
      (when (and dir (not (member dir stops))
                 (let ((file-name-handler-alist (if local nil file-name-handler-alist)))
                   (and (file-accessible-directory-p dir) (file-readable-p dir))))
        (let ((candidates (let ((file-name-handler-alist (if local nil file-name-handler-alist)))
                            (directory-files dir t "\\.jai\\'" t))))
          (dolist (candidate candidates)
            (when (and (not (equal candidate file))
                       (let ((file-name-handler-alist (if local nil file-name-handler-alist)))
                         (and (file-regular-p candidate) (file-readable-p candidate)))
                       (member file (jai-ts-mode-index--loads candidate)))
              (push candidate parents))))
        (setq dir (let ((file-name-handler-alist (if local nil file-name-handler-alist)))
                    (unless (or (file-exists-p (expand-file-name ".git" dir))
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

(defun jai-ts-mode-index--canonical (file directories)
  "Resolve FILE, sharing parent directory truenames for one load traversal."
  (let ((file-name-handler-alist
         (if (or (null file-name-handler-alist) (not (file-remote-p file)))
             nil file-name-handler-alist)))
    (if (or (memq system-type '(windows-nt ms-dos cygwin))
            (not (file-name-absolute-p file)) (file-symlink-p file))
        (file-truename file)
      (concat (jai-ts-mode-index--dir-truename (file-name-directory file) directories)
              (file-name-nondirectory file)))))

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

(defun jai-ts-mode-index--discover ()
  "Prefer the configured entry point only when it loads this source."
  (let* ((file buffer-file-name)
         (root (and file jai-ts-mode-entry-file (expand-file-name jai-ts-mode-entry-file)))
         (graph (and root (not (file-remote-p root)) (file-regular-p root)
                     (jai-ts-mode-index--closure root))))
    (if (and graph (assoc file graph)) graph
      (jai-ts-mode-index--closure file t))))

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
                         (seq-find (lambda (e) (equal (jai-ts-mode-entry-name e) (cadr spec)))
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

(defun jai-ts-mode-index--exports (file &optional visited)
  (let ((key (jai-ts-mode-index--canonical
              file (or jai-ts-mode-index--directories
                       (make-hash-table :test #'equal)))))
    (prog1 (or (gethash key jai-ts-mode-index--memo)
               (unless (member key visited)
                 (puthash key (jai-ts-mode-index--read-exports file key visited)
                          jai-ts-mode-index--memo)))
      (jai-ts-mode-index--observe-alias file))))

(defun jai-ts-mode-index--read-exports (file key &optional visited)
  "Follow public imports, stopping cycles on the current path."
  (unless (member key visited)
    (let* ((dirs (or jai-ts-mode-index--directories (make-hash-table :test #'equal)))
           (closure (jai-ts-mode-index--closure file))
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
           (own (seq-filter #'jai-ts-mode-entry-name entries)))
      (append own (jai-ts-mode-index--imports entries own (cons key visited))))))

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
      (or (= (cdr version) (buffer-chars-modified-tick))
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
  "Use a moving position for lazy member lookup after a body edit."
  (or (and jai-ts-mode-index-typing jai-ts-mode-index--locations
           (gethash entry jai-ts-mode-index--locations))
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
                                 do (when (member (jai-ts-mode-entry-kind e)
                                                  '("struct_declaration" "enum_declaration"))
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
          private shared imported preload others)
      ;; Inside a declaration, resolve private types in its own file.  A nil
      ;; module root means a sibling in the current application's load graph.
      (pcase-dolist (`(,file . ,entries)
                     (cond ((and inside (nth 1 namespace))
                            (jai-ts-mode-index--closure (nth 1 namespace)))
                           ((or inside (not (consp namespace))) (jai-ts-mode-index--application))))
        (when file
          (puthash file (if (and inside (nth 1 namespace)) (nth 1 namespace) :app)
                   jai-ts-mode-index--file-modules))
        (dolist (e entries)
          (unless (eq (car (jai-ts-mode-entry-spec e)) 'load)
            (if (eq (jai-ts-mode-entry-scope e) 'file)
                (when (equal file (if inside (nth 2 namespace) buffer-file-name)) (push e private))
              (when (or include-current (not (equal file buffer-file-name))) (push e others))
              (push e shared)))))
      (let ((aliases (append private shared)))
        (cond
         ((or inside (null namespace))
          (setq imported (jai-ts-mode-index--imports aliases aliases nil))
          (when-let* ((sdk (or jai-ts-mode-jai-directory (jai-ts-mode-index--detect-directory)))
                      (file (expand-file-name "modules/Preload.jai" sdk))
                      ((not (file-remote-p file))))
            (cond ((jai-ts-mode-index--readable-p file)
                   (setq preload (jai-ts-mode-index--exports file)))
                  (jai-ts-mode-index--observed
                   (puthash file :missing jai-ts-mode-index--observed)))))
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

(defun jai-ts-mode-index--overlay (deps entries)
  "Overlay current declarations without traversing dependencies again."
  (let ((table (copy-hash-table (car deps))) shared private)
    (when-let* ((mods (gethash (car deps) jai-ts-mode-index--table-modules)))
      (puthash table mods jai-ts-mode-index--table-modules))
    (dolist (e entries)
      (if (eq (jai-ts-mode-entry-scope e) 'file) (push e private) (push e shared)))
    (dolist (tier (list (append (nreverse shared) (cdr deps)) (nreverse private)))
      (maphash (lambda (name values) (puthash name values table))
               (jai-ts-mode-index--table tier)))
    table))

;; A shared application owns imported and module-level declarations.  Never
;; mutate its tables when a file has private names or an edited declaration.
(cl-defstruct (jai-ts-mode-index--base (:constructor jai-ts-mode-index--make-base))
  imports public sources aliases expires versions names imported modules buckets)
(cl-defstruct (jai-ts-mode-index--view (:constructor jai-ts-mode-index--make-view))
  base overlay)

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
          (if jai-ts-mode-jai-directory (expand-file-name jai-ts-mode-jai-directory)
            (jai-ts-mode-index--detect-directory))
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

(defun jai-ts-mode-index--unchanged-p (file previous &optional now buffers)
  "Check FILE against PREVIOUS, including import search precedence."
  (if (eq previous :missing)
      (not (and (file-attributes file) (jai-ts-mode-index--readable-p file)))
    (let ((now-ver (jai-ts-mode-index--version file now buffers)))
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
  (let* ((file-name-handler-alist nil)
         (now (float-time))
         (buffers (jai-ts-mode-index--buffer-table))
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
                         (jai-ts-mode-index--unchanged-p file previous now buffers))))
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
           (puthash name
                    (or (append values
                                (seq-remove (lambda (e) (equal (jai-ts-mode-entry-file e) buffer-file-name))
                                            (gethash name public)))
                        (gethash name (jai-ts-mode-index--base-imports base)))
                    overlay))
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
                            (= (jai-ts-mode-index--bucket-key (aref name 0)) key))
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

(defun jai-ts-mode-index-completion-table (view locals)
  "Return a completion table for VIEW and LOCALS, or nil if no names exist."
  (if (hash-table-p view)
      (let ((names (hash-table-keys view)))
        (dolist (local locals)
          (unless (gethash (car local) view) (push (car local) names)))
        names)
    (let* ((base (jai-ts-mode-index--view-base view))
           (has-any (or locals
                        (> (hash-table-count (jai-ts-mode-index--base-imports base)) 0)
                        (> (hash-table-count (jai-ts-mode-index--base-public base)) 0)
                        (> (hash-table-count (jai-ts-mode-index--view-overlay view)) 0))))
      (when has-any
        ;; Verify overlay did not remove every name when base has only removed names.
        (if (or locals
                (> (+ (hash-table-count (jai-ts-mode-index--base-imports base))
                      (hash-table-count (jai-ts-mode-index--base-public base)))
                   (hash-table-count (jai-ts-mode-index--view-overlay view)))
                (jai-ts-mode-index-names view))
            (lambda (string pred action)
              (if (or (eq action 'metadata) (eq (car-safe action) 'boundaries))
                  nil
                (let ((candidates
                       (if (zerop (length string))
                           (let ((all (jai-ts-mode-index-names view)))
                             (dolist (local locals)
                               (unless (jai-ts-mode-index-get (car local) view)
                                 (push (car local) all)))
                             all)
                         (jai-ts-mode-index--bucket-names view (aref string 0) locals))))
                  (complete-with-action action candidates string pred)))))))))

(defun jai-ts-mode-index-names (view)
  "Return unique visible names.  Treat the returned list as read-only."
  (if (hash-table-p view) (hash-table-keys view)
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
                              all))))
           removed)
      (maphash (lambda (name values)
                 (cond ((not values) (setq removed t))
                       ((not (or (gethash name imports) (gethash name public))) (push name names))))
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

(defun jai-ts-mode-index-view (&optional namespace)
  "Return visible names.  Explicit navigation always validates disk state."
  (if (file-remote-p (jai-ts-mode-index-directory)) (make-hash-table :test #'equal)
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
                      (jai-ts-mode-index--dependencies namespace)))))
           (table (cond (namespace (car deps))
                        ((and valid (eq entries (nth 3 old))) (nth 4 old))
                        (key (jai-ts-mode-index--file-view deps entries))
                        (t (jai-ts-mode-index--overlay deps entries)))))
      (when key
        (when (and jai-ts-mode-index-typing (not jai-ts-mode-cache--transient))
          (if valid (cl-incf jai-ts-mode-index--snapshot-hits)
            (cl-incf jai-ts-mode-index--snapshot-misses)))
        (jai-ts-mode-cache-store
         namespace (list key (cond (valid (nth 1 old)) (namespace (+ 3 (float-time)))
                                   (t (jai-ts-mode-index--base-expires deps))) deps entries table)))
      table)))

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
  (when (and (not noninteractive) buffer-file-name (not (file-remote-p buffer-file-name)))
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
        jai-ts-mode--bindings-cache nil))

(provide 'jai-ts-mode-index)
;;; jai-ts-mode-index.el ends here
