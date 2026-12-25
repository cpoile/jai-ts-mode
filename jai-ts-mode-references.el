;;; jai-ts-mode-references.el --- Source-aware cross-file references -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'project)
(require 'xref)
(require 'jai-ts-mode-targets)
(require 'jai-ts-mode-ripgrep)

(defcustom jai-ts-mode-reference-scope 'project
  "Where to check references to resolved non-local names.
Application checks files connected by #load.  Project adds Jai
files reported by project.el.  Nil delegates non-local searches."
  :type '(choice (const application) (const project) (const nil))
  :group 'jai-ts)

(defun jai-ts-mode-references--coordinate (file pos)
  "Identify POS in FILE across different spellings of the same source."
  (cons (and file (jai-ts-mode-index--canonical file jai-ts-mode-index--directories)) pos))

(defun jai-ts-mode-references--identity (entry)
  (jai-ts-mode-references--coordinate (jai-ts-mode-entry-file entry) (jai-ts-mode-entry-pos entry)))

(defvar jai-ts-mode-references--shared nil
  "A shared or one-name table, or :full to use normal resolution.")

(defvar jai-ts-mode-references--aggregate nil
  "An exported top-level type sought during this reference search.")

(defun jai-ts-mode-references--aggregate (name targets graph)
  "Find a single exported struct or enum declaration among TARGETS."
  (when (length= targets 1)
    (cl-loop for (file . entries) in graph
             when (equal (caar targets) (jai-ts-mode-index--canonical file jai-ts-mode-index--directories))
             return (seq-find
                     (lambda (e)
                       (and (equal (jai-ts-mode-entry-name e) name)
                            (= (jai-ts-mode-entry-pos e) (cdar targets))
                            (eq (jai-ts-mode-entry-scope e) 'export)
                            (member (jai-ts-mode-entry-kind e) '("struct_declaration" "enum_declaration"))))
                     entries))))

(defun jai-ts-mode-references--direct (name target)
  "Return a one-name view when the load graph proves visibility of TARGET.
A file-private or application declaration shadows every open import.
Otherwise an unfiltered direct import suffices for type membership.
Let the ordinary resolver handle reexports and other uncertain cases."
  (let (private shared imports)
    (unless jai-ts-mode-index--graph
      (setq jai-ts-mode-index--graph (jai-ts-mode-index--application)))
    (pcase-dolist (`(,file . ,entries) jai-ts-mode-index--graph)
      (dolist (e entries)
        (let ((local (eq (jai-ts-mode-entry-scope e) 'file)))
          (when (and (or (not local) (equal file buffer-file-name))
                     (or local (not (eq (car (jai-ts-mode-entry-spec e)) 'load))))
            (cond ((equal name (jai-ts-mode-entry-name e))
                   (if local (push e private) (push e shared)))
                  ((and (not (jai-ts-mode-entry-name e))
                        (not (jai-ts-mode-entry-using e))
                        (memq (car (jai-ts-mode-entry-spec e)) '(module dir file)))
                   (push e imports)))))))
    ;; A graph deduplicated by truename may include a symlink in place
    ;; of this path.  Full resolution overlays the visiting spelling.
    (when-let* (((assoc buffer-file-name jai-ts-mode-index--graph))
                ;; A sibling loaded by the other arm of #if may define
                ;; the same aggregate.  Let the file overlay decide.
                ((not (cdr shared)))
                (found (or private shared
                          (and (seq-some (lambda (e) (equal (jai-ts-mode-index-target e)
                                                           (jai-ts-mode-entry-file target))) imports)
                               (list target)))))
      (jai-ts-mode-index--table (nreverse found)))))

(defun jai-ts-mode-references--targets (name node)
  "Resolve the declaration or use at NODE to source coordinates."
  (let ((binding (jai-ts-mode-targets-binding name node)))
    (cond
     ((jai-ts-mode-declaration-name-p node)
      (list (jai-ts-mode-references--coordinate buffer-file-name (treesit-node-start node))))
     ((and (cdr binding)
           (equal (treesit-node-type (treesit-node-parent (cdr binding))) "procedure_declaration"))
      (mapcar #'jai-ts-mode-references--identity
              (jai-ts-mode-targets-local-procedures name node (cdr binding))))
     (binding
      (when (cdr binding) (list (jai-ts-mode-references--coordinate buffer-file-name (treesit-node-start (cdr binding))))))
     (t
      (let ((call (equal (treesit-node-field-name node) "function")))
        (when (and jai-ts-mode-references--aggregate (not jai-ts-mode-references--shared)
                   (not call) (not (equal (treesit-node-field-name node) "member"))
                   (not (jai-ts-mode-targets-label-p node)))
          (setq jai-ts-mode-references--shared
                (or (jai-ts-mode-references--direct name jai-ts-mode-references--aggregate) :full)))
        ;; A call may require overload filtering against other imports.
        (mapcar #'jai-ts-mode-references--identity
                (jai-ts-mode-targets
                 name node (unless (or (eq jai-ts-mode-references--shared :full)
                                       (and call jai-ts-mode-references--aggregate))
                             jai-ts-mode-references--shared))))))))

(defvar tramp-verbose)

(defun jai-ts-mode-references--project-files (project)
  "List PROJECT files quietly when VC probes optional remote metadata."
  ;; TRAMP reports a missing .gitmodules even when project.el handles it.
  ;; Unhandled errors still propagate to the caller.
  (if (file-remote-p (project-root project))
      (let ((tramp-verbose 0)) (project-files project))
    (project-files project)))

(defun jai-ts-mode-references--files (graph project)
  (let ((files (mapcar #'car graph)))
    (when project
      (let* ((process-file-side-effects nil)
             (root (project-root project))
             (paths (jai-ts-mode-references--project-files project)))
        ;; Some project providers rely on tools only installed locally.
        (when-let* (((file-remote-p root))
                    ((not (seq-some (lambda (p) (string-suffix-p ".jai" p)) paths)))
                    (vc (project-try-vc root))
                    ((not (equal project vc))))
          (setq paths (jai-ts-mode-references--project-files vc)))
        (dolist (path paths)
          (when (string-suffix-p ".jai" path)
            (let ((file (expand-file-name path root)))
              (when (jai-ts-mode-index-same-host-p file default-directory)
                (push file files)))))))
    (sort (delete-dups files) #'string<)))

(defun jai-ts-mode-references--matches (name targets &optional pattern)
  "Check complete identifier tokens against TARGETS, skipping shadowing locals."
  (let ((case-fold-search nil)
        (jai-ts-mode-using--sources (make-hash-table :test #'eql))
        (jai-ts-mode-types--memo (make-hash-table :test #'equal))
        results)
    (goto-char (point-min))
    (while (if pattern (re-search-forward pattern nil t) (search-forward name nil t))
      (let* ((pos (match-beginning 0))
             (node (treesit-node-at pos 'jai)))
        (when (and (equal (treesit-node-type node) "identifier")
                   (= pos (treesit-node-start node)) (= (point) (treesit-node-end node))
                   (or (not pattern) (equal name (jai-ts-mode--identifier node)))
                   (not (jai-ts-mode-declaration-name-p node))
                   (save-excursion
                     (seq-intersection targets (jai-ts-mode-references--targets name node) #'equal)))
          (save-excursion
            (let ((end (point)))
              (goto-char pos)
              (push (xref-make-match
                     (jai-ts-mode--source-line end)
                     (xref-make-file-location buffer-file-name (line-number-at-pos)
                                              (- pos (line-beginning-position)))
                     (- end pos)) results))))))
    (nreverse results)))

(defvar jai-ts-mode-references--negative nil
  "Disk versions without a candidate for the last name and escape pattern.
Keep only one search, and never retain a source buffer or parser.")

(defun jai-ts-mode-references--candidate (name escaped)
  "Find a possible identifier, skipping substrings such as Table in Hash_Table."
  (goto-char (point-min))
  (let* ((case-fold-search nil)
         (pattern (and escaped (save-excursion (search-forward "\\" nil t)) escaped)))
    (catch 'found
      (while (if pattern (re-search-forward pattern nil t) (search-forward name nil t))
        (unless (or (looking-at-p "[a-zA-Z0-9_]")
                    (let ((c (char-before (match-beginning 0))))
                      (and c (or (= c ?_) (<= ?a c ?z) (<= ?A c ?Z)))))
          (throw 'found (or pattern t)))))))

(defvar jai-ts-mode-references--parser nil
  "Scratch buffer with a single parser, owned by the active search.")

(defun jai-ts-mode-references--scan (file name targets graph shared escaped scratch misses)
  "Check FILE without running file-local variables, hooks or a language server."
  (let* ((sdk jai-ts-mode-jai-directory) (roots jai-ts-mode-module-path)
         (entry (jai-ts-mode-index-entry))
         (version (jai-ts-mode-index--version file))
         (source (and (bufferp (car version)) (car version))))
    (when jai-ts-mode-index--observed (puthash file version jai-ts-mode-index--observed))
    (when (or source (and version (not (equal version (gethash file misses)))
                          (file-regular-p file) (file-readable-p file)))
      (with-current-buffer scratch
        (erase-buffer)
        (if source
            (insert (with-current-buffer source
                      (save-restriction
                        (widen)
                        (buffer-substring-no-properties (point-min) (point-max)))))
          (insert-file-contents file))
        (let ((candidate (jai-ts-mode-references--candidate name escaped)))
          (if (not candidate)
              (progn (unless source (puthash file version misses)) nil)
            ;; Reuse the parser but never borrow another file's local state.
            (with-current-buffer jai-ts-mode-references--parser
              (erase-buffer)
              (insert-buffer-substring scratch)
              (unless (treesit-parser-list) (treesit-parser-create 'jai))
              (let ((buffer-file-name file)
                    (default-directory (file-name-directory file))
                    (jai-ts-mode-jai-directory sdk) (jai-ts-mode-module-path roots)
                    (jai-ts-mode-entry-file entry)
                    (jai-ts-mode-index--graph graph)
                    (jai-ts-mode-references--shared shared)
                    (jai-ts-mode-cache--transient t)
                    (jai-ts-mode-index-typing t))
                (prog1 (jai-ts-mode-references--matches name targets (and (stringp candidate) candidate))
                  (jai-ts-mode-index-stop))))))))))

(defun jai-ts-mode-references--unique (groups)
  "Merge reference GROUPS, reporting one hit per physical source location.
Scan each spelling first, as relative imports can resolve differently."
  (let ((seen (make-hash-table :test #'equal)) result)
    (dolist (hits groups)
      (when hits
        (let* ((file (xref-file-location-file (xref-item-location (car hits))))
               (key (jai-ts-mode-index--canonical file jai-ts-mode-index--directories)))
          (dolist (hit hits)
            (let* ((loc (xref-item-location hit))
                   (id (list key (xref-file-location-line loc) (xref-file-location-column loc))))
              (unless (gethash id seen)
                (puthash id t seen)
                (push hit result)))))))
    (nreverse result)))

(defvar jai-ts-mode-references--last nil
  "Last project search: key, observed source versions and matching xrefs.")

(defun jai-ts-mode-references--attached-p (path version)
  "Never reuse a search made with or applied to a detached buffer.
A modified symlink can keep its buffer tick across a change of target."
  (if (eq version :missing)
      (not (gethash path (car jai-ts-mode-index--buffers)))
    (or (not (bufferp (car-safe version)))
        (and (buffer-live-p (car version)) (jai-ts-mode-index--readable-p path)
             (with-current-buffer (car version)
               (and buffer-file-name
                    (equal buffer-file-truename
                           (abbreviate-file-name (file-truename buffer-file-name)))))))))

(defun jai-ts-mode-references--fresh-p (versions)
  "Recheck disk sources, live edits and missing import candidates."
  (let ((file-name-handler-alist (and (file-remote-p default-directory) file-name-handler-alist))
        (now (float-time)))
    (cl-loop for path being the hash-keys of versions using (hash-values version)
             always (if (eq version :missing)
                        (and (not (jai-ts-mode-index--readable-p path))
                             (jai-ts-mode-references--attached-p path version))
                      (and version (equal version (jai-ts-mode-index--version path now))
                           (jai-ts-mode-references--attached-p path version))))))

(defun jai-ts-mode-references--collect (files graph name targets escaped misses)
  "Scan FILES in their own scopes, sharing the origin GRAPH where possible."
  (let ((jai-ts-mode-index--graph graph)
        (jai-ts-mode-index--module-closures (make-hash-table :test #'equal))
        (jai-ts-mode-index--inside-views (make-hash-table :test #'equal))
        (members (make-hash-table :test #'equal))
        (shared (and jai-ts-mode-references--aggregate
                     (jai-ts-mode-index--table (list jai-ts-mode-references--aggregate))))
        (scratch (generate-new-buffer " *jai-reference-scan*" t))
        (jai-ts-mode-references--parser (generate-new-buffer " *jai-reference-parse*" t))
        hits)
    (unwind-protect
        (jai-ts-mode-index--with-scratch
          (pcase-dolist (`(,file . ,entries) graph)
            (puthash file (if (seq-some (lambda (e)
                                          (or (and (eq 'file (jai-ts-mode-entry-scope e))
                                                   (or (not jai-ts-mode-references--aggregate)
                                                       (equal name (jai-ts-mode-entry-name e))))
                                              ;; A conditional sibling may need its own overlay.
                                              (and (equal name (jai-ts-mode-entry-name e))
                                                   (member (jai-ts-mode-entry-kind e)
                                                           '("struct_declaration" "enum_declaration")))))
                                        entries)
                              'private 'shared)
                     members))
          (unless (file-remote-p default-directory)
            (jai-ts-mode-ripgrep-prefilter files name misses))
          (dolist (file files)
            (let ((kind (gethash file members)))
              (when (and (eq kind 'shared) (not shared))
                ;; No file owns the common view, so exclude all file-private names.
                (let ((buffer-file-name nil))
                  (setq shared (jai-ts-mode-index--overlay
                                (jai-ts-mode-index--dependencies nil) nil))))
              (push (jai-ts-mode-references--scan
                     file name targets (and kind graph) (and (eq kind 'shared) shared)
                     escaped scratch misses)
                    hits))))
      (kill-buffer jai-ts-mode-references--parser)
      (kill-buffer scratch))
    (jai-ts-mode-references--unique (nreverse hits))))

(defun jai-ts-mode-references--search (graph project name targets escaped)
  "Reuse at most one project result, after checking membership and dependencies."
  (let* ((root (and project (project-root project)))
         (all (jai-ts-mode-references--files graph project))
         (files (if (and root (file-remote-p root) (jai-ts-mode-index-same-host-p root default-directory))
                    (jai-ts-mode-ripgrep-remote-candidates all name root)
                  all))
         (key (list name escaped jai-ts-mode-reference-prefilter
                    coding-system-for-read (copy-tree file-coding-system-alist)
                    (or root default-directory)))
         (query (and project
                     (list key targets files buffer-file-name default-directory (mapcar #'car graph)
                           jai-ts-mode-entry-file
                           (jai-ts-mode-index-sdk)
                           (copy-sequence jai-ts-mode-module-path))))
         (last jai-ts-mode-references--last))
    (if (and query (equal query (car last)) (jai-ts-mode-references--fresh-p (cadr last)))
        (copy-sequence (nth 2 last))
      (let* ((jai-ts-mode-index--observed (and query (make-hash-table :test #'equal)))
             (misses (if (equal key (car jai-ts-mode-references--negative))
                         (cdr jai-ts-mode-references--negative)
                       (cdr (setq jai-ts-mode-references--negative
                                  (cons key (make-hash-table :test #'equal))))))
             (hits (jai-ts-mode-references--collect files graph name targets escaped misses)))
        ;; Consult and other front ends may sort the list destructively.
        (when query
          (setq jai-ts-mode-references--last
                (and (length< hits 2000)
                     (cl-loop for path being the hash-keys of jai-ts-mode-index--observed
                              using (hash-values version)
                              always (jai-ts-mode-references--attached-p path version))
                     (list query jai-ts-mode-index--observed (copy-sequence hits)))))
        hits))))

(defun jai-ts-mode-references (name node)
  "Return (resolved . XREFS) for a known source name, nil for fallback."
  (when (and jai-ts-mode-reference-scope buffer-file-name
             (equal (treesit-node-type node) "identifier")
             (equal name (jai-ts-mode--identifier node)))
    (jai-ts-mode-index-with-gc
     (save-match-data
       (save-excursion
         (save-restriction
           (widen)
           ;; Temporary scan buffers borrow file names but never own edits.
           (when-let* ((jai-ts-mode-index--buffers (jai-ts-mode-index--buffer-table))
                       (jai-ts-mode-index--directories (make-hash-table :test #'equal))
                       (targets (jai-ts-mode-references--targets name node)))
             (let* ((graph (jai-ts-mode-index--application))
                    (jai-ts-mode-references--aggregate
                     (jai-ts-mode-references--aggregate name targets graph))
                    (project (and (eq jai-ts-mode-reference-scope 'project)
                                  (let ((process-file-side-effects nil))
                                    (project-current nil))))
                    (escaped (jai-ts-mode--identifier-pattern name))
                    (results (jai-ts-mode-references--search graph project name targets escaped)))
                 ;; Without a project the graph cannot find external importers.
                 (when (or results project (eq jai-ts-mode-reference-scope 'application))
                   (cons 'resolved results))))))))))

(provide 'jai-ts-mode-references)
;;; jai-ts-mode-references.el ends here
