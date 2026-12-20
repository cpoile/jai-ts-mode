;;; jai-ts-mode-iteration.el --- Navigate to custom Jai loops -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-types)

(defun jai-ts-mode-iteration--macro-p (entry)
  "Check the actual procedure modifier, even for multiline signatures."
  (jai-ts-mode-index--read-source
   entry
   (lambda ()
     (let* ((id (treesit-node-at (jai-ts-mode-index-position entry) 'jai))
            (proc (jai-ts-mode-index-child (treesit-node-parent id) "procedure")))
       (and proc (not (treesit-node-check proc 'has-error))
            (seq-some (lambda (child)
                        (and (equal (treesit-node-type child) "procedure_modifier")
                             (equal (treesit-node-text child t) "#expand")))
                      (treesit-node-children proc t)))))))

(defun jai-ts-mode-iteration--match (entries view actual)
  "Find one expansion accepting ACTUAL among ENTRIES from VIEW.
Jai passes the container by pointer and permits a by-value parameter.
An unknown receiver or competing expansion prevents a unique jump."
  (when (jai-ts-mode-index-hydrate-entries entries t)
    (catch 'ambiguous
      (let (match)
        (dolist (entry entries)
          (let ((params (jai-ts-mode-entry-parameters entry)))
            (when (and (equal (jai-ts-mode-entry-kind entry) "procedure_declaration")
                       (not (jai-ts-mode-entry-result entry))
                       (equal (mapcar (lambda (param) (nth 3 param)) (cdr params))
                              '("Code" "For_Flags" "Scope" "Scope")))
              (let* ((formal (jai-ts-mode-types--formal entry (car params) view))
                     (receiver (if (and (zerop (car actual)) (eq (car formal) 1))
                                   (cons 1 (cdr actual)) actual))
                     (compatible (jai-ts-mode-types--nominal-match receiver formal)))
                (when (and compatible (jai-ts-mode-iteration--macro-p entry))
                  (when (or match (eq compatible :unknown)) (throw 'ambiguous nil))
                  (setq match entry))))))
        match))))

(defun jai-ts-mode-iteration--resolve (token loop iter)
  "Resolve the declared expansion at TOKEN for LOOP over ITER."
  (let* ((locals (jai-ts-mode-visible-locals iter (treesit-node-start iter)))
         (jai-ts-mode-types--overload-views (make-hash-table :test #'equal))
         ;; The operand and the macro may come from different modules.
         (actual (let ((jai-ts-mode-types--views (make-hash-table :test #'equal)))
                   (jai-ts-mode-types--operand iter locals)))
         ;; The grammar accepts repeated prefixes.  Do not choose between them.
         (explicit (seq-filter (lambda (n) (equal (treesit-node-field-name n) "expansion"))
                               (treesit-node-children loop t)))
         (name (cond ((null explicit) "for_expansion")
                     ((null (cdr explicit)) (jai-ts-mode--identifier (car explicit))))))
    (when (and name actual (<= (car actual) 1))
      (let* ((jai-ts-mode-types--views (make-hash-table :test #'equal))
             (entries (car (jai-ts-mode-types--select name token locals)))
             (view (gethash nil jai-ts-mode-types--views)))
        ;; Only the application tier combines overloads with imports.
        ;; Lexical declarations and block imports shadow other scopes.
        (when (and view (eq entries (jai-ts-mode-index-get name view)))
          (setq entries (jai-ts-mode-index-call-entries name view)))
        (jai-ts-mode-iteration--match entries view actual)))))

(defun jai-ts-mode-iteration-target ()
  "Return the unique declared expansion of the loop at point, if provable.
Resolve the container before the loop bindings enter scope.  Never
evaluate the macro or infer the iterator variables from its body."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (when-let* ((token (jai-ts-mode--node-at-point))
                    ((equal (treesit-node-type token) "for"))
                    (loop (treesit-node-parent token))
                    ((equal (treesit-node-type loop) "for_statement"))
                    ((not (treesit-node-check loop 'has-error)))
                    (iter (treesit-node-child-by-field-name loop "iterator"))
                    ((not (equal (treesit-node-type iter) "range_expression"))))
          (jai-ts-mode-index-with-gc
            (jai-ts-mode-iteration--resolve token loop iter)))))))

(provide 'jai-ts-mode-iteration)
;;; jai-ts-mode-iteration.el ends here
