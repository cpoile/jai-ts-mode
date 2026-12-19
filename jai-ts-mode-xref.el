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

(defvar-local jai-ts-mode-xref-fallback-backend nil
  "Optional xref backend for unresolved definitions and non-local references.
When nil, use xref's default project search for non-local references.")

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

(defun jai-ts-mode-xref--entry (file)
  "Return an xref to the beginning of FILE."
  (xref-make (file-name-nondirectory file) (xref-make-file-location file 1 0)))

(defun jai-ts-mode-xref--source-item (entry)
  (if-let* ((target (jai-ts-mode-index-target entry)))
      (jai-ts-mode-xref--entry target)
    (if-let* ((file (jai-ts-mode-entry-file entry)))
        (when (jai-ts-mode-index-hydrate entry)
          (xref-make-match (jai-ts-mode-entry-summary entry)
                           (xref-make-file-location file (jai-ts-mode-entry-line entry)
                                                    (jai-ts-mode-entry-column entry))
                           (length (jai-ts-mode-entry-name entry))))
      (jai-ts-mode-xref--item (jai-ts-mode-entry-pos entry)))))

(defun jai-ts-mode-xref--source-definitions (node name)
  "Find the source of a path, namespace, or imported name at NODE."
  (if-let* ((spec (and node (jai-ts-mode-source-directive node))))
      (when-let* ((file (jai-ts-mode-index-resolve spec (jai-ts-mode-index-directory))))
        (list (jai-ts-mode-xref--entry file)))
    (let ((entries (jai-ts-mode-targets name node)))
      (jai-ts-mode-index-hydrate-entries
       (cl-loop for e in entries unless (jai-ts-mode-entry-spec e) collect e))
      (delq nil (mapcar #'jai-ts-mode-xref--source-item entries)))))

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
  (let (matches)
    (cond
     ((jai-ts-mode-xref-local-p identifier)
      (save-restriction
        (widen)
        (let* ((positions (jai-ts-mode-xref--local))
               (id (treesit-node-at (car positions) 'jai)))
          ;; A procedure parameter can also have named uses in its callers.
          (if (and (equal (treesit-node-type (treesit-node-parent id)) "parameter")
                   (setq matches (jai-ts-mode-references identifier id)))
              (cdr matches)
            (mapcar #'jai-ts-mode-xref--item (cdr positions))))))
     ((setq matches (jai-ts-mode-references identifier (jai-ts-mode-xref--node))) (cdr matches))
     (jai-ts-mode-xref-fallback-backend
      (xref-backend-references jai-ts-mode-xref-fallback-backend identifier))
     (t (cl-call-next-method)))))

(provide 'jai-ts-mode-xref)
;;; jai-ts-mode-xref.el ends here
