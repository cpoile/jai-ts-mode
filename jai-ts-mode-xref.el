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

(require 'jai-ts-mode-references)
(require 'jai-ts-mode-iteration)

(defvar-local jai-ts-mode-xref-fallback-backend nil
  "Optional xref backend for unresolved definitions and non-local references.
When nil, use xref's default project search for non-local references.")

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
              (cons key (when-let* ((node (jai-ts-mode--node-at-point)))
                          (mapcar #'treesit-node-start
                                  (jai-ts-mode-local-occurrences node))))))
      (cdr jai-ts-mode-xref--cache))))

(defun jai-ts-mode-xref-backend ()
  "Offer xref for identifiers, source directives and resolved custom loops."
  (when (and (treesit-parser-list) (not (use-region-p)))
    ;; Use the same parser range throughout lookup.  Emacs 29 can
    ;; invalidate nodes when switching between narrow and wide trees.
    (save-restriction
      (widen)
      (let ((node (jai-ts-mode--node-at-point)))
        (when (and node (or (equal (treesit-node-type node) "identifier")
                            (jai-ts-mode-source-directive node)
                            (and (equal (treesit-node-type node) "for")
                                 (jai-ts-mode-iteration-target))))
          'jai-ts-mode)))))

(defun jai-ts-mode-xref--item (pos &optional file)
  "Make a match for the identifier at POS, using FILE for an unvisited file."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char pos)
      (let ((end (treesit-node-end (treesit-node-at pos 'jai))))
        (xref-make-match
         (jai-ts-mode--source-line end)
         (if (or file buffer-file-name)
             (xref-make-file-location (or file buffer-file-name) (line-number-at-pos)
                                      (- (point) (line-beginning-position)))
           (xref-make-buffer-location (current-buffer) (point)))
         (- end pos))))))

(defun jai-ts-mode-xref--entry (file)
  "Return an xref to the beginning of FILE."
  (xref-make (file-name-nondirectory file) (xref-make-file-location file 1 0)))

(defun jai-ts-mode-xref--name-length (entry)
  "Measure the original spelling in ENTRY's source line."
  (let ((name (jai-ts-mode-entry-name entry))
        (line (jai-ts-mode-entry-summary entry))
        (col (jai-ts-mode-entry-column entry))
        (case-fold-search nil))
    (if (and (string-search "\\" line col)
             (eq col (string-match (jai-ts-mode--identifier-pattern name) line col)))
        (- (match-end 0) col)
      (length name))))

(defun jai-ts-mode-xref--source-item (entry)
  (if-let* ((target (jai-ts-mode-index-target entry)))
      (jai-ts-mode-xref--entry target)
    (if-let* ((file (jai-ts-mode-entry-file entry)))
        (when (jai-ts-mode-index-hydrate entry)
          (xref-make-match (jai-ts-mode-entry-summary entry)
                           (xref-make-file-location file (jai-ts-mode-entry-line entry)
                                                    (jai-ts-mode-entry-column entry))
                           (jai-ts-mode-xref--name-length entry)))
      (jai-ts-mode-xref--item (jai-ts-mode-entry-pos entry)))))

(defun jai-ts-mode-xref--source-definitions (node name)
  "Find the source of a path, namespace, or imported name at NODE."
  (if-let* ((spec (and node (jai-ts-mode-source-directive node))))
      (when-let* ((file (jai-ts-mode-index-resolve spec (jai-ts-mode-index-directory))))
        (list (jai-ts-mode-xref--entry file)))
    (if (jai-ts-mode-targets-member-declaration-p node)
        (list (jai-ts-mode-xref--item (treesit-node-start node)))
      (let ((entries (jai-ts-mode-targets name node)))
        (jai-ts-mode-index-hydrate-entries
         (cl-loop for e in entries unless (jai-ts-mode-entry-spec e) collect e))
        (delq nil (mapcar #'jai-ts-mode-xref--source-item entries))))))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql jai-ts-mode)))
  (save-restriction
    (widen)
    (when-let* ((node (jai-ts-mode--node-at-point)))
      (or (cadr (jai-ts-mode-source-directive node))
          (and (equal (treesit-node-type node) "for") "for")
          (and (equal (treesit-node-type node) "identifier")
               (jai-ts-mode--identifier node))))))

(defun jai-ts-mode-xref-local-p (identifier)
  "Return non-nil when IDENTIFIER at point resolves to a lexical binding."
  (and (equal identifier (xref-backend-identifier-at-point 'jai-ts-mode))
       (jai-ts-mode-xref--local) t))

(cl-defmethod xref-backend-definitions ((_backend (eql jai-ts-mode)) identifier)
  (let ((at-point (equal identifier (xref-backend-identifier-at-point 'jai-ts-mode))))
    (or (when-let* ((decl (and at-point (car (jai-ts-mode-xref--local)))))
          (save-restriction
            (widen)
            (let ((id (treesit-node-at decl 'jai)))
              (if (equal (treesit-node-type (treesit-node-parent id)) "procedure_declaration")
                  (mapcar #'jai-ts-mode-xref--source-item
                          (jai-ts-mode-targets-local-procedures identifier (jai-ts-mode--node-at-point) id))
                (list (jai-ts-mode-xref--item decl))))))
        (save-restriction
          (widen)
          (let ((node (and at-point (jai-ts-mode--node-at-point))))
            (if (equal (treesit-node-type node) "for")
                (when-let* ((entry (jai-ts-mode-iteration-target))
                            (item (jai-ts-mode-xref--source-item entry)))
                  (list item))
              (jai-ts-mode-xref--source-definitions node identifier))))
        (when jai-ts-mode-xref-fallback-backend
          (xref-backend-definitions jai-ts-mode-xref-fallback-backend identifier)))))

(defun jai-ts-mode-xref--procedure-references (name node root)
  "Match overloads and named arguments within lexical ROOT only."
  (let ((targets (jai-ts-mode-references--targets name node)))
    (cl-loop for id in (jai-ts-mode--identifiers-named root name)
             when (and (not (jai-ts-mode-declaration-name-p id))
                       (seq-intersection targets (jai-ts-mode-references--targets name id) #'equal))
             collect (jai-ts-mode-xref--item (treesit-node-start id)))))

(cl-defmethod xref-backend-references ((_backend (eql jai-ts-mode)) identifier)
  (let (matches)
    (cond
     ((jai-ts-mode-xref-local-p identifier)
      (save-restriction
        (widen)
        (let* ((positions (jai-ts-mode-xref--local))
               (id (treesit-node-at (car positions) 'jai))
               (kind (treesit-node-type (treesit-node-parent id)))
               (owner (jai-ts-mode--procedure id)))
          (cond
           ((equal kind "procedure_declaration")
            (jai-ts-mode-xref--procedure-references
             identifier (jai-ts-mode--node-at-point) (treesit-node-parent (treesit-node-parent id))))
           ((and (equal kind "parameter") (jai-ts-mode--procedure owner))
            (jai-ts-mode-xref--procedure-references identifier id (jai-ts-mode--binding-root id)))
           ((and (equal kind "parameter") (equal (treesit-node-type owner) "procedure_declaration")
                 (setq matches (jai-ts-mode-references identifier id)))
            (cdr matches))
           (t (mapcar #'jai-ts-mode-xref--item (cdr positions)))))))
     ((setq matches
            (save-restriction
              ;; Tree-sitter nodes taken before widening can have stale parents.
              (widen)
              (let* ((node (jai-ts-mode--node-at-point))
                     (root (and node (jai-ts-mode-targets-label-p node)
                                (equal identifier (jai-ts-mode--identifier node))
                                (jai-ts-mode--binding-root node)))
                     (entries (and root (jai-ts-mode-targets identifier node))))
                (if (and entries
                         (seq-every-p
                          (lambda (e)
                            (and (equal (jai-ts-mode-entry-kind e) "parameter")
                                 (equal (jai-ts-mode-entry-file e) buffer-file-name)
                                 (<= (treesit-node-start root) (jai-ts-mode-entry-pos e))
                                 (< (jai-ts-mode-entry-pos e) (treesit-node-end root))
                                 (jai-ts-mode--procedure
                                  (jai-ts-mode--procedure
                                   (treesit-node-at (jai-ts-mode-entry-pos e) 'jai)))))
                          entries))
                    (cons 'resolved (jai-ts-mode-xref--procedure-references identifier node root))
                  (jai-ts-mode-references identifier node)))))
      (cdr matches))
     (jai-ts-mode-xref-fallback-backend
      (xref-backend-references jai-ts-mode-xref-fallback-backend identifier))
     (t (cl-call-next-method)))))

(provide 'jai-ts-mode-xref)
;;; jai-ts-mode-xref.el ends here
