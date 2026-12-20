;;; jai-ts-mode-using.el --- Procedure-local Jai using declarations -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-index)

(declare-function jai-ts-mode-types--lookup "jai-ts-mode-types" (name namespace locals &optional node shared))
(declare-function jai-ts-mode-types--expression "jai-ts-mode-types" (node locals indices depth &optional slot))
(declare-function jai-ts-mode-types--nested-scope "jai-ts-mode-types" (base &optional mode))

(defvar jai-ts-mode-using--query
  (treesit-query-compile
   'jai '((parameter (using_prefix)) @decl (using_statement) @decl)))

(defvar jai-ts-mode-using--resolving nil
  "Non-nil while resolving a receiver, to prevent recursive promotion.")

(defvar jai-ts-mode-using--sources nil
  "Procedure start to declarations, bound during one file's reference scan.")

(defun jai-ts-mode-using--declarations (owner pos)
  "Capture declarations before POS, or once per OWNER in a reference scan."
  (let* ((start (treesit-node-start owner))
         (cached (if jai-ts-mode-using--sources
                     (gethash start jai-ts-mode-using--sources :missing)
                   :missing)))
    (if (not (eq cached :missing)) cached
      (let* ((end (if jai-ts-mode-using--sources (treesit-node-end owner) pos))
             (decls (when (save-excursion
                            (goto-char end)
                            (let ((case-fold-search nil)) (search-backward "using" start t)))
                      (treesit-query-capture owner jai-ts-mode-using--query nil end t))))
        (when jai-ts-mode-using--sources (puthash start decls jai-ts-mode-using--sources))
        decls))))

(defun jai-ts-mode-using--visible-p (decl body pos)
  "Check whether DECL introduces names at POS in procedure BODY."
  (and (<= (treesit-node-end decl) pos)
       (not (treesit-node-check decl 'has-error))
       (let ((parent (treesit-node-parent decl)))
         (if (equal (treesit-node-type decl) "parameter")
             ;; Exclude signatures of callbacks and nested procedures.
             (treesit-node-eq (treesit-node-parent (treesit-node-parent parent))
                              (treesit-node-parent body))
           (and (jai-ts-mode--block-start parent)
                (<= (treesit-node-start body) (treesit-node-start parent))
                (< pos (treesit-node-end parent)))))))

(defun jai-ts-mode-using--receiver (decl &optional name)
  "Resolve DECL before later shadowing, optionally for a single NAME."
  (let* ((jai-ts-mode-using--resolving t)
         (var (jai-ts-mode-index-child decl "variable_declaration"))
         (binding (or var (when-let* ((alias (jai-ts-mode-index-child decl "const_declaration"))
                                      ((jai-ts-mode-index-child alias "import")))
                            alias)))
         (expr (if binding (treesit-node-child-by-field-name binding "name")
                 (or (jai-ts-mode-index-child decl "identifier")
                     (and (equal (treesit-node-type decl) "using_statement")
                          (jai-ts-mode-index-child decl "member_expression")))))
         (root expr))
    (while (and (equal (treesit-node-type root) "member_expression")
                (treesit-node-child-by-field-name root "member"))
      (setq root (treesit-node-child-by-field-name root "object")))
    (when (and (equal (treesit-node-type root) "identifier")
               (or (not binding)
                   (= 1 (cl-count-if #'jai-ts-mode-declaration-name-p
                                     (treesit-node-children binding t)))))
      (cond
       ;; A module already has an index.  Avoid flattening and reindexing
       ;; its exports just to ask whether one name is promoted.
       ((and name binding (not var))
        (when-let* ((spec (jai-ts-mode-source-directive (jai-ts-mode-index--initializer binding expr)))
                    (file (jai-ts-mode-index-resolve spec (jai-ts-mode-index-directory)))
                    (scope (cons 'module file)))
          (cons (jai-ts-mode-types--lookup name scope nil) scope)))
       ((and var (not (treesit-node-child-by-field-name var "type")))
        (when-let* ((value (treesit-node-child-by-field-name var "value")))
          (jai-ts-mode-types--expression
           value (jai-ts-mode-visible-locals value (treesit-node-start value)) 0 0)))
       (t
        (let ((locals (jai-ts-mode-visible-locals root (treesit-node-end decl))))
          (when (assoc (jai-ts-mode--identifier root) locals)
            (jai-ts-mode-types--expression expr locals 0 0))))))))

(defun jai-ts-mode-using-members (node pos &optional only)
  "Map promoted names at POS in NODE's procedure to (ENTRIES . NAMESPACE).
When ONLY is supplied, consider only that name.
An empty ENTRIES list masks a global when promotions are ambiguous."
  (when-let* (((and node (not jai-ts-mode-using--resolving)))
              (owner (jai-ts-mode--runtime-owner node))
              ((member (treesit-node-type owner) '("procedure_declaration" "procedure_literal" "run_block")))
              (decls (jai-ts-mode-using--declarations owner pos))
              (body (jai-ts-mode-index-child owner "block"))
              ((<= (treesit-node-start body) pos)))
    (let ((table (make-hash-table :test #'equal)))
      (dolist (decl decls)
        (when-let* (((jai-ts-mode-using--visible-p decl body pos))
                    (filter (jai-ts-mode-index-using decl))
                    ((or (eq filter t) (member (car filter) '("only" "except"))))
                    ((or (not only) (jai-ts-mode-index--allowed filter only)))
                    (base (jai-ts-mode-using--receiver decl only)))
          ;; An unqualified field needs the same nested aliases as a.b.
          (let ((scope (or (jai-ts-mode-types--nested-scope base) (cdr base))))
            (maphash
             (lambda (name entries)
               (when (if only (equal name only) (jai-ts-mode-index--allowed filter name))
                 (puthash name
                          (if (or (gethash name table)
                                  (and (cdr entries)
                                       ;; A single using receiver may declare
                                       ;; alternatives in different #if branches.
                                       (not (seq-some #'jai-ts-mode-index-branch entries))
                                       (not (seq-every-p
                                             (lambda (e) (equal (jai-ts-mode-entry-kind e)
                                                                "procedure_declaration"))
                                             entries))))
                              '(nil)
                            (cons entries scope))
                          table)))
             (jai-ts-mode-index--table (car base))))))
      (unless (zerop (hash-table-count table)) table))))

(defun jai-ts-mode-using-selection (name node)
  "Return the promoted binding of NAME at NODE, including ambiguity."
  (when-let* ((node) (table (jai-ts-mode-using-members node (treesit-node-start node) name)))
    (gethash name table)))

(defun jai-ts-mode-using-view (view node pos)
  "Overlay promotions at POS near NODE without mutating the shared VIEW."
  (let ((imports (jai-ts-mode-index-local-imports node))
        (members (jai-ts-mode-using-members node pos)))
    (if (not (or imports members)) view
      (let ((overlay (copy-hash-table (if (hash-table-p view) view
                                        (jai-ts-mode-index--view-overlay view)))))
        (when imports
          (maphash (lambda (name entries) (puthash name entries overlay)) imports))
        (when members
          (maphash (lambda (name selected)
                     (if (and (hash-table-p view) (null (car selected))) (remhash name overlay)
                       (puthash name (car selected) overlay)))
                   members))
        (if (hash-table-p view) overlay
          (jai-ts-mode-index--make-view :base (jai-ts-mode-index--view-base view)
                                        :overlay overlay))))))

(provide 'jai-ts-mode-using)
;;; jai-ts-mode-using.el ends here
