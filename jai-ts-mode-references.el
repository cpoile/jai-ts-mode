;;; jai-ts-mode-references.el --- Source-aware cross-file references -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'project)
(require 'xref)
(require 'jai-ts-mode-types)

(defcustom jai-ts-mode-reference-scope 'project
  "Where to check references to resolved non-local names.
Application checks files connected by #load.  Project adds local Jai
files reported by project.el.  Nil delegates non-local searches."
  :type '(choice (const application) (const project) (const nil))
  :group 'jai-ts)

(defun jai-ts-mode-references--identity (entry)
  (cons (jai-ts-mode-entry-file entry) (jai-ts-mode-entry-pos entry)))

(defvar jai-ts-mode-references--shared nil
  "Name table shared by files without private declarations during a search.")

(defun jai-ts-mode-references--targets (name node)
  "Resolve the declaration or use at NODE to source coordinates."
  (if (jai-ts-mode-declaration-name-p node)
      (list (cons buffer-file-name (treesit-node-start node)))
    (let* ((member (equal (treesit-node-field-name node) "member"))
           (fn (if member (treesit-node-parent node) node))
           (parent (treesit-node-parent fn))
           (entries (if (and (not member) jai-ts-mode-references--shared)
                        (gethash name jai-ts-mode-references--shared)
                      (jai-ts-mode-types-lookup name node))))
      (mapcar #'jai-ts-mode-references--identity
              (if (and (cdr entries) (equal (treesit-node-field-name fn) "function"))
                  (jai-ts-mode-call-filter entries parent
                                           (jai-ts-mode-visible-locals node (treesit-node-start node)))
                entries)))))

(defun jai-ts-mode-references--files (graph project)
  (let ((files (mapcar #'car graph)))
    (when project
      (dolist (path (project-files project))
        (when (and (string-suffix-p ".jai" path) (not (file-remote-p path)))
          (push (expand-file-name path (project-root project)) files))))
    (sort (delete-dups files) #'string<)))

(defun jai-ts-mode-references--matches (name targets)
  "Check complete identifier tokens against TARGETS, skipping shadowing locals."
  (let ((case-fold-search nil) results)
    (goto-char (point-min))
    (while (search-forward name nil t)
      (let* ((pos (- (point) (length name)))
             (node (treesit-node-at pos 'jai)))
        (when (and (equal (treesit-node-type node) "identifier")
                   (= pos (treesit-node-start node)) (= (point) (treesit-node-end node))
                   (not (jai-ts-mode-declaration-name-p node))
                   (not (and (equal (treesit-node-type (treesit-node-parent node)) "field_initializer")
                             (equal (treesit-node-field-name node) "name")))
                   (or (equal (treesit-node-field-name node) "member")
                       (not (assoc name (jai-ts-mode-visible-locals node pos))))
                   (save-excursion
                     (seq-intersection targets (jai-ts-mode-references--targets name node) #'equal)))
          (push (xref-make-match
                 (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                 (xref-make-file-location buffer-file-name (line-number-at-pos pos)
                                          (- pos (line-beginning-position)))
                 (length name)) results))))
    (nreverse results)))

(defun jai-ts-mode-references--scan (file name targets graph shared)
  "Check FILE without running file-local variables, hooks or a language server."
  (let ((sdk jai-ts-mode-jai-directory) (roots jai-ts-mode-module-path)
        (entry (and jai-ts-mode-entry-file (expand-file-name jai-ts-mode-entry-file)))
        (source (get-file-buffer file)))
    (when (or source (and (file-regular-p file) (file-readable-p file)))
      (with-temp-buffer
        (if source
            (insert (with-current-buffer source
                      (save-restriction
                        (widen)
                        (buffer-substring-no-properties (point-min) (point-max)))))
          (insert-file-contents file))
        (goto-char (point-min))
        (let ((case-fold-search nil))
          (when (search-forward name nil t)
            (treesit-parser-create 'jai)
            (let ((buffer-file-name file)
                  (default-directory (file-name-directory file))
                  (jai-ts-mode-jai-directory sdk) (jai-ts-mode-module-path roots)
                  (jai-ts-mode-entry-file entry)
                  (jai-ts-mode-index--graph graph)
                  (jai-ts-mode-references--shared shared)
                  (jai-ts-mode-cache--transient t)
                  (jai-ts-mode-index-typing t))
              (jai-ts-mode-references--matches name targets))))))))

(defun jai-ts-mode-references (name node)
  "Return (resolved . XREFS) for a known source name, nil for fallback."
  (when (and jai-ts-mode-reference-scope buffer-file-name
             (not (file-remote-p buffer-file-name))
             (equal (treesit-node-type node) "identifier")
             (equal name (treesit-node-text node t)))
    (jai-ts-mode-index-with-gc
     (save-match-data
       (save-excursion
         (save-restriction
           (widen)
           (when-let* ((targets (jai-ts-mode-references--targets name node)))
             (let* ((graph (jai-ts-mode-index--application))
                    (project (and (eq jai-ts-mode-reference-scope 'project) (project-current nil)))
                    (members (make-hash-table :test #'equal))
                    (jai-ts-mode-index--graph graph)
                    shared hits)
               (pcase-dolist (`(,file . ,entries) graph)
                 (puthash file (if (seq-some (lambda (e) (eq 'file (jai-ts-mode-entry-scope e))) entries)
                                   'private 'shared)
                          members))
               (dolist (file (jai-ts-mode-references--files graph project))
                 (let ((kind (gethash file members)))
                   (when (and (eq kind 'shared) (not shared))
                     ;; No file owns the common view, so exclude all file-private names.
                     (let ((buffer-file-name nil))
                       (setq shared (jai-ts-mode-index--overlay
                                     (jai-ts-mode-index--dependencies nil) nil))))
                   (push (jai-ts-mode-references--scan file name targets (and kind graph)
                                                       (and (eq kind 'shared) shared))
                         hits)))
               (let ((results (apply #'append (nreverse hits))))
                 ;; Without a project the graph cannot find external importers.
                 (when (or results project (eq jai-ts-mode-reference-scope 'application))
                   (cons 'resolved results)))))))))))

(provide 'jai-ts-mode-references)
;;; jai-ts-mode-references.el ends here
