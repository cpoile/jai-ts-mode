;;; jai-ts-mode-using.el --- Procedure-local Jai using declarations -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-index)

(declare-function jai-ts-mode-types--expression "jai-ts-mode-types" (node locals indices depth &optional slot))

(defvar jai-ts-mode-using--query
  (treesit-query-compile
   'jai '((parameter (using_prefix) name: (identifier) @source)
          (using_statement (identifier) @source))))

(defun jai-ts-mode-using--visible-p (decl body pos)
  "Check whether DECL introduces names at POS in procedure BODY."
  (and (<= (treesit-node-end decl) pos)
       (not (treesit-node-check decl 'has-error))
       (let ((parent (treesit-node-parent decl)))
         (if (equal (treesit-node-type decl) "parameter")
             ;; Exclude signatures of callbacks and nested procedures.
             (treesit-node-eq (treesit-node-parent (treesit-node-parent parent))
                              (treesit-node-parent body))
           (and (equal (treesit-node-type parent) "block")
                (<= (treesit-node-start body) (treesit-node-start parent))
                (< pos (treesit-node-end parent)))))))

(defun jai-ts-mode-using-members (node pos)
  "Return a table of members promoted at POS in NODE's procedure.
Resolve each local receiver in its own lexical scope.  A nil value
masks a global of the same name when two promotions are ambiguous."
  (when-let* ((owner (jai-ts-mode--runtime-owner node))
              ((member (treesit-node-type owner) '("procedure_declaration" "procedure_literal")))
              ((save-excursion
                 (goto-char pos)
                 (let ((case-fold-search nil))
                   (search-backward "using" (treesit-node-start owner) t))))
              (body (jai-ts-mode-index-child owner "block"))
              ((<= (treesit-node-start body) pos)))
    (let ((table (make-hash-table :test #'equal)))
      (dolist (id (treesit-query-capture owner jai-ts-mode-using--query nil pos t))
        (when-let* ((decl (treesit-node-parent id))
                    ((jai-ts-mode-using--visible-p decl body pos))
                    (filter (jai-ts-mode-index-using decl))
                    ((or (eq filter t) (member (car filter) '("only" "except"))))
                    (locals (jai-ts-mode-visible-locals id (treesit-node-end decl)))
                    ((assoc (treesit-node-text id t) locals))
                    (members (car (jai-ts-mode-types--expression id locals 0 0))))
          (maphash
           (lambda (name entries)
             (when (jai-ts-mode-index--allowed filter name)
               (puthash name
                        (and (eq (gethash name table :absent) :absent)
                             (or (not (cdr entries))
                                 (seq-every-p (lambda (e) (equal (jai-ts-mode-entry-kind e)
                                                                 "procedure_declaration"))
                                              entries))
                             entries)
                        table)))
           (jai-ts-mode-index--table members))))
      (unless (zerop (hash-table-count table)) table))))

(defun jai-ts-mode-using-view (view node pos)
  "Overlay promotions at POS near NODE without mutating the shared VIEW."
  (if-let* ((members (jai-ts-mode-using-members node pos)))
      (let ((overlay (copy-hash-table (if (hash-table-p view) view
                                        (jai-ts-mode-index--view-overlay view)))))
        (maphash (lambda (name entries)
                   (if (and (hash-table-p view) (null entries)) (remhash name overlay)
                     (puthash name entries overlay)))
                 members)
        (if (hash-table-p view) overlay
          (jai-ts-mode-index--make-view :base (jai-ts-mode-index--view-base view)
                                        :overlay overlay)))
    view))

(provide 'jai-ts-mode-using)
;;; jai-ts-mode-using.el ends here
