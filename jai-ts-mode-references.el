;;; jai-ts-mode-references.el --- Source-aware cross-file references -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'project)
(require 'xref)
(require 'jai-ts-mode-targets)

(defcustom jai-ts-mode-reference-scope 'project
  "Where to check references to resolved non-local names.
Application checks files connected by #load.  Project adds local Jai
files reported by project.el.  Nil delegates non-local searches."
  :type '(choice (const application) (const project) (const nil))
  :group 'jai-ts)

(defun jai-ts-mode-references--coordinate (file pos)
  "Identify POS in FILE across different spellings of the same source."
  (cons (and file (jai-ts-mode-index--canonical file jai-ts-mode-index--directories)) pos))

(defun jai-ts-mode-references--identity (entry)
  (jai-ts-mode-references--coordinate (jai-ts-mode-entry-file entry) (jai-ts-mode-entry-pos entry)))

(defvar jai-ts-mode-references--shared nil
  "Name table shared by files without private declarations during a search.")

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
     (t (mapcar #'jai-ts-mode-references--identity
                (jai-ts-mode-targets name node jai-ts-mode-references--shared))))))

(defun jai-ts-mode-references--files (graph project)
  (let ((files (mapcar #'car graph)))
    (when project
      (dolist (path (project-files project))
        (when (and (string-suffix-p ".jai" path) (not (file-remote-p path)))
          (push (expand-file-name path (project-root project)) files))))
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
          (push (xref-make-match
                 (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                 (xref-make-file-location buffer-file-name (line-number-at-pos pos)
                                          (- pos (line-beginning-position)))
                 (- (point) pos)) results))))
    (nreverse results)))

(defvar jai-ts-mode-references--negative nil
  "Disk versions without a candidate for the last name and escape pattern.
Keep only one search, and never retain a source buffer or parser.")

(defun jai-ts-mode-references--candidate (name escaped)
  "Find a possible identifier, skipping substrings such as Table in Hash_Table."
  (goto-char (point-min))
  (let ((case-fold-search nil))
    (or (and escaped (save-excursion (search-forward "\\" nil t))
             (re-search-forward escaped nil t) escaped)
        (catch 'found
          (while (search-forward name nil t)
            (unless (or (looking-at-p "[a-zA-Z0-9_]")
                        (let ((c (char-before (match-beginning 0))))
                          (and c (or (= c ?_) (<= ?a c ?z) (<= ?A c ?Z)))))
              (throw 'found t)))))))

(defun jai-ts-mode-references--scan (file name targets graph shared escaped scratch misses)
  "Check FILE without running file-local variables, hooks or a language server."
  (let* ((sdk jai-ts-mode-jai-directory) (roots jai-ts-mode-module-path)
         (entry (and jai-ts-mode-entry-file (expand-file-name jai-ts-mode-entry-file)))
         (version (jai-ts-mode-index--version file))
         (source (and (bufferp (car version)) (car version))))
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
            ;; Only hits need a parser and independent per-file lookup state.
            (with-temp-buffer
              (insert-buffer-substring scratch)
              (treesit-parser-create 'jai)
              (let ((buffer-file-name file)
                    (default-directory (file-name-directory file))
                    (jai-ts-mode-jai-directory sdk) (jai-ts-mode-module-path roots)
                    (jai-ts-mode-entry-file entry)
                    (jai-ts-mode-index--graph graph)
                    (jai-ts-mode-references--shared shared)
                    (jai-ts-mode-cache--transient t)
                    (jai-ts-mode-index-typing t))
                (jai-ts-mode-references--matches name targets (and (stringp candidate) candidate))))))))))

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

(defun jai-ts-mode-references (name node)
  "Return (resolved . XREFS) for a known source name, nil for fallback."
  (when (and jai-ts-mode-reference-scope buffer-file-name
             (not (file-remote-p buffer-file-name))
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
                    (project (and (eq jai-ts-mode-reference-scope 'project) (project-current nil)))
                    (members (make-hash-table :test #'equal))
                    ;; Keep the literal fast path for ordinary names and
                    ;; for files without identifier escapes.
                    (escaped (when (or (equal (treesit-node-field-name node) "member")
                                       (jai-ts-mode-targets-label-p node)
                                       (jai-ts-mode--member-owner (treesit-node-parent node)))
                               (mapconcat (lambda (c) (regexp-quote (char-to-string c)))
                                          name (rx (? "\\")))))
                    (key (cons name escaped))
                    (misses (if (equal key (car jai-ts-mode-references--negative))
                                (cdr jai-ts-mode-references--negative)
                              (cdr (setq jai-ts-mode-references--negative
                                         (cons key (make-hash-table :test #'equal))))))
                    (jai-ts-mode-index--graph graph)
                    shared hits)
               (pcase-dolist (`(,file . ,entries) graph)
                 (puthash file (if (seq-some (lambda (e) (eq 'file (jai-ts-mode-entry-scope e))) entries)
                                   'private 'shared)
                          members))
               (let ((scratch (generate-new-buffer " *jai-reference-scan*" t)))
                 (unwind-protect
                     (dolist (file (jai-ts-mode-references--files graph project))
                       (let ((kind (gethash file members)))
                         (when (and (eq kind 'shared) (not shared))
                           ;; No file owns the common view, so exclude all file-private names.
                           (let ((buffer-file-name nil))
                             (setq shared (jai-ts-mode-index--overlay
                                           (jai-ts-mode-index--dependencies nil) nil))))
                         (push (jai-ts-mode-references--scan
                                file name targets (and kind graph) (and (eq kind 'shared) shared)
                                escaped scratch misses)
                               hits)))
                   (kill-buffer scratch)))
               (let ((results (jai-ts-mode-references--unique (nreverse hits))))
                 ;; Without a project the graph cannot find external importers.
                 (when (or results project (eq jai-ts-mode-reference-scope 'application))
                   (cons 'resolved results)))))))))))

(provide 'jai-ts-mode-references)
;;; jai-ts-mode-references.el ends here
