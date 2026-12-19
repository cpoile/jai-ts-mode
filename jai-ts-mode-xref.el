;;; jai-ts-mode-xref.el --- Tree-sitter navigation for Jai -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: MIT

;;; Commentary:
;; Resolve lexical names in the current procedure and file-scope definitions
;; in the source files reachable through literal #load and #import directives.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'treesit)
(require 'xref)

(declare-function jai-ts-mode-local-occurrences "jai-ts-mode" (node))
(declare-function jai-ts-mode-source-directive "jai-ts-mode" (node))
(declare-function jai-ts-mode-source-index "jai-ts-mode" ())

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

(defvar-local jai-ts-mode-xref-fallback-backend nil
  "Optional xref backend for unresolved definitions and non-local references.
When nil, use xref's default project search for non-local references.")

(defun jai-ts-mode-xref--detect-directory ()
  "Find an installation from a Jai compiler in PATH without executing it."
  (cl-loop for command in '("jai" "jai-macos" "jai-linux")
           for exe = (executable-find command)
           when exe
           thereis (let ((root (expand-file-name "../" (file-name-directory
                                                       (file-truename exe)))))
                     (and (file-directory-p (expand-file-name "modules" root)) root))))

(defun jai-ts-mode-xref--node ()
  "Return the leaf at point, accepting point just after an identifier."
  (let* ((bounds (bounds-of-thing-at-point 'symbol))
         (pos (if (and bounds (= (cdr bounds) (point))) (1- (point)) (point)))
         (node (treesit-node-at pos 'jai)))
    ;; On whitespace `treesit-node-at' can return a neighboring token.
    (and node (<= (treesit-node-start node) pos) (< pos (treesit-node-end node)) node)))

(defvar-local jai-ts-mode-xref--cache nil)

(defun jai-ts-mode-xref--local ()
  "Return positions of the local declaration and its uses.
Cache positions because restoring a restriction can invalidate syntax nodes."
  ;; Resolve against the entire procedure even in a narrowed buffer.
  (save-restriction
    (widen)
    (let ((key (cons (buffer-chars-modified-tick) (point))))
      (unless (equal key (car jai-ts-mode-xref--cache))
        (setq jai-ts-mode-xref--cache
              (cons key (when-let* ((node (jai-ts-mode-xref--node)))
                          (mapcar #'treesit-node-start
                                  (jai-ts-mode-local-occurrences node))))))
      (cdr jai-ts-mode-xref--cache))))

(defun jai-ts-mode-xref-backend ()
  "Offer standard xref navigation for Jai identifiers and source directives."
  (when (and (treesit-parser-list) (not (use-region-p)))
    (let ((node (jai-ts-mode-xref--node)))
      (when (and node (or (equal (treesit-node-type node) "identifier")
                          (jai-ts-mode-source-directive node)))
        'jai-ts-mode))))

(defun jai-ts-mode-xref--item (pos &optional file)
  "Make a match for the identifier at POS, using FILE for an unvisited file."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char pos)
      (xref-make-match
       (buffer-substring-no-properties (line-beginning-position) (line-end-position))
       (if (or file buffer-file-name)
           (xref-make-file-location (or file buffer-file-name) (line-number-at-pos)
                                    (- (point) (line-beginning-position)))
         (xref-make-buffer-location (current-buffer) (point)))
       (- (treesit-node-end (treesit-node-at pos 'jai)) pos)))))

(defun jai-ts-mode-xref--module-dirs (dir)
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
                                   (jai-ts-mode-xref--detect-directory))))
               (list (expand-file-name "modules" root)))))))

(defun jai-ts-mode-xref--resolve (spec dir)
  "Resolve a source directive SPEC relative to DIR without running Jai."
  (pcase-let* ((`(,kind ,path) spec)
               (path (subst-char-in-string ?\\ ?/ path))
               (base (expand-file-name path dir))
               (files
                (pcase kind
                  ('module
                   (cl-loop for root in (jai-ts-mode-xref--module-dirs dir)
                            for prefix = (expand-file-name path root)
                            append (list (concat prefix ".jai")
                                         (expand-file-name "module.jai" prefix))))
                  ('dir (list (expand-file-name "module.jai" base)))
                  (_ (list base)))))
    (seq-find (lambda (file)
                (and (not (file-remote-p file))
                     (file-regular-p file) (file-readable-p file)))
              files)))

(defvar jai-ts-mode-xref--files (make-hash-table :test #'equal)
  "Local file names mapped to (VERSION . INDEX), without retaining parsers.")

(defun jai-ts-mode-xref--index (file)
  "Index the current buffer for FILE without opening other source buffers."
  (save-restriction
    (widen)
    (let* ((index (jai-ts-mode-source-index))
           (names (make-hash-table :test #'equal)))
      (pcase-dolist (`(,name . ,pos) (car index))
        (push (jai-ts-mode-xref--item pos file) (gethash name names)))
      (cons names (cdr index)))))

(defun jai-ts-mode-xref--file-index (file)
  "Reuse parsed names until FILE changes on disk or in a visiting buffer."
  (let* ((buf (get-file-buffer file))
         (version (if buf
                      (with-current-buffer buf (cons buf (buffer-chars-modified-tick)))
                    (file-attribute-modification-time (file-attributes file))))
         (cached (gethash file jai-ts-mode-xref--files)))
    (unless (equal version (car cached))
      (let ((index
             (if buf
                 (with-current-buffer buf (jai-ts-mode-xref--index file))
               (with-temp-buffer
                 (insert-file-contents file)
                 (treesit-parser-create 'jai)
                 (jai-ts-mode-xref--index file)))))
        (when (> (hash-table-count jai-ts-mode-xref--files) 512)
          (clrhash jai-ts-mode-xref--files))
        (puthash file (setq cached (cons version index)) jai-ts-mode-xref--files)))
    (cdr cached)))

(defun jai-ts-mode-xref--module (file name &optional member-file)
  "Find NAME in FILE and its #load closure, returning (DEFINITIONS . IMPORTS).
With MEMBER-FILE, return nil unless the closure includes that file."
  (let ((pending (list file)) (seen (make-hash-table :test #'equal)) defs imports)
    (while pending
      (let* ((path (pop pending))
             (dir (file-name-directory path))
             (key (file-truename path)))
        (unless (gethash key seen)
          (puthash key t seen)
          (let ((index (jai-ts-mode-xref--file-index path)))
            (setq defs (append (gethash name (car index)) defs))
            (pcase-dolist (`(,alias . ,spec) (cdr index))
              (when-let* ((target (jai-ts-mode-xref--resolve spec dir)))
                (if (eq (car spec) 'load)
                    (push target pending)
                  (cl-pushnew (cons alias target) imports :test #'equal))))))))
    (when (or (not member-file) (gethash (file-truename member-file) seen))
      (cons (nreverse defs) (nreverse imports)))))

(defun jai-ts-mode-xref--scope (file name)
  "Include siblings only if their entry point actually loads FILE."
  (let* ((dir (file-name-directory file))
         (root (locate-dominating-file dir "module.jai")))
    (or (cl-loop for entry in (list (and root (expand-file-name "module.jai" root))
                                    (expand-file-name "main.jai" dir))
                 when (and entry (not (equal entry file)) (file-regular-p entry))
                 thereis (jai-ts-mode-xref--module entry name file))
        (jai-ts-mode-xref--module file name))))

(defun jai-ts-mode-xref--entry (file)
  "Return an xref to the beginning of FILE."
  (xref-make (file-name-nondirectory file) (xref-make-file-location file 1 0)))

(defun jai-ts-mode-xref--source-definitions (node name)
  "Find the source of a path, namespace, or imported name at NODE."
  (if-let* ((spec (and node (jai-ts-mode-source-directive node))))
      (when-let* ((dir (if buffer-file-name (file-name-directory buffer-file-name)
                         default-directory))
                  ((not (file-remote-p dir)))
                  (file (jai-ts-mode-xref--resolve spec dir)))
        (list (jai-ts-mode-xref--entry file)))
    (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
      (let* ((member (and node (equal (treesit-node-field-name node) "member")))
             (object (and member (treesit-node-child (treesit-node-parent node) 0 t)))
             (alias (and object (not (treesit-node-eq object node))
                         (treesit-node-text object t)))
             (scope (jai-ts-mode-xref--scope buffer-file-name name))
             (imports (cdr scope)))
        (cond
         (member
          (when-let* ((file (and alias (cdr (assoc alias imports))))
                      ;; A local of the same name hides the imported namespace.
                      ((not (jai-ts-mode-local-occurrences object))))
            (car (jai-ts-mode-xref--module file name))))
         ((assoc name imports)
          (list (jai-ts-mode-xref--entry (cdr (assoc name imports)))))
         ((car scope))
         (t (cl-loop for (ns . file) in imports
                     unless ns append (car (jai-ts-mode-xref--module file name)))))))))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql jai-ts-mode)))
  (when-let* ((node (jai-ts-mode-xref--node)))
    (or (cadr (jai-ts-mode-source-directive node))
        (and (equal (treesit-node-type node) "identifier")
             (treesit-node-text node t)))))

(defun jai-ts-mode-xref-local-p (identifier)
  "Return non-nil when IDENTIFIER at point resolves to a lexical binding."
  (and (equal identifier (xref-backend-identifier-at-point 'jai-ts-mode))
       (jai-ts-mode-xref--local) t))

(cl-defmethod xref-backend-definitions ((_backend (eql jai-ts-mode)) identifier)
  (let ((at-point (equal identifier (xref-backend-identifier-at-point 'jai-ts-mode))))
    (or (when-let* ((decl (and at-point (car (jai-ts-mode-xref--local)))))
          (list (jai-ts-mode-xref--item decl)))
        (save-restriction
          (widen)
          (jai-ts-mode-xref--source-definitions
           (and at-point (jai-ts-mode-xref--node)) identifier))
        (when jai-ts-mode-xref-fallback-backend
          (xref-backend-definitions jai-ts-mode-xref-fallback-backend identifier)))))

(cl-defmethod xref-backend-references ((_backend (eql jai-ts-mode)) identifier)
  (cond
   ((jai-ts-mode-xref-local-p identifier)
    (mapcar #'jai-ts-mode-xref--item (cdr (jai-ts-mode-xref--local))))
   (jai-ts-mode-xref-fallback-backend
    (xref-backend-references jai-ts-mode-xref-fallback-backend identifier))
   (t (cl-call-next-method))))

(provide 'jai-ts-mode-xref)
;;; jai-ts-mode-xref.el ends here
