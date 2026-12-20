;;; sdk-audit.el --- Cross-check every SDK member use -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;; Batch only.  Run against a local SDK, without executing Jai code.

(require 'jai-ts-mode)
(require 'jai-ts-mode-xref)
(require 'jai-ts-mode-completion)

(defvar jai-ts-mode-audit--counts (make-hash-table :test #'equal))

(defun jai-ts-mode-audit--count (key &optional n)
  (cl-incf (gethash key jai-ts-mode-audit--counts 0) (or n 1)))

(defun jai-ts-mode-audit--location (node)
  (format "%s:%d:%d" (file-relative-name buffer-file-name jai-ts-mode-jai-directory)
          (line-number-at-pos (treesit-node-start node))
          (save-excursion (goto-char (treesit-node-start node)) (- (point) (line-beginning-position)))))

(defvar jai-ts-mode-audit--group nil)
(defvar jai-ts-mode-audit--table nil)
(defvar jai-ts-mode-audit--expected nil)

(defun jai-ts-mode-audit--observe (table &rest _)
  "Capture the actual CAPF table before it is wrapped in a completion function."
  (setq jai-ts-mode-audit--table table))

(defun jai-ts-mode-audit--source (item)
  (let ((loc (xref-item-location item)))
    (list (xref-file-location-file loc) (xref-file-location-line loc)
          (xref-file-location-column loc))))

(defun jai-ts-mode-audit--enums (root)
  "Independently read the declarations in the unary-dot and case tutorials."
  (let ((file (file-relative-name buffer-file-name jai-ts-mode-jai-directory)))
    (when (member file '("how_to/014_enum_unary_dot.jai" "how_to/027_if_case.jai"))
      (let* ((query '([(expression_statement (identifier) @id)
                       (const_declaration name: (identifier) @id)]))
             (enums (cl-loop for id in (treesit-query-capture root query nil nil t)
                             for pos = (treesit-node-start id)
                             when (jai-ts-mode--ancestor id "enum_declaration" t)
                             collect (list (jai-ts-mode--identifier id) buffer-file-name
                                           (line-number-at-pos pos)
                                           (save-excursion
                                             (goto-char pos) (- pos (line-beginning-position)))))))
        (unless (and enums (length= (delete-dups (mapcar #'car enums)) (length enums)))
          (error "Missing or ambiguous tutorial enum declarations"))
        enums))))

(defun jai-ts-mode-audit--member (id)
  "Check identifier selection, actual xref locations and CAPF membership at ID."
  (goto-char (treesit-node-start id))
  (let* ((name (jai-ts-mode--identifier id))
         (expr (treesit-node-parent id))
         (literal (and (equal (treesit-node-type expr) "member_expression")
                       (not (treesit-node-child-by-field-name expr "object"))))
         (kind (if literal (concat "literal/" (treesit-node-type (treesit-node-parent expr)))
                 (treesit-node-type expr)))
         ;; Batch the bulk pass like completion.  Keep the tutorials on
         ;; the ordinary xref path as an independent check.
         (jai-ts-mode-index-typing (not jai-ts-mode-audit--expected))
         (jai-ts-mode-audit--table nil)
         (targets (mapcar #'jai-ts-mode-audit--source
                          (xref-backend-definitions 'jai-ts-mode name))))
    (unless (equal name (xref-backend-identifier-at-point 'jai-ts-mode))
      (error "Incorrect identifier at start of %s" name))
    (when (and literal jai-ts-mode-audit--expected)
      (unless (equal targets (list (cdr (assoc name jai-ts-mode-audit--expected))))
        (error "Wrong tutorial enum target for %s: %S" name targets))
      (jai-ts-mode-audit--count (file-name-nondirectory buffer-file-name))
      (jai-ts-mode-audit--count "verified tutorial literals"))
    (goto-char (treesit-node-end id))
    (let* ((cap (jai-ts-mode-completion-at-point))
           (suggested (and cap (= (car cap) (treesit-node-start id))
                           (= (cadr cap) (point))
                           (test-completion (treesit-node-text id t) (nth 2 cap))))
           (status (if targets (if suggested "both" "target-only")
                     (if suggested "completion-only" "unknown"))))
      (jai-ts-mode-audit--count status)
      (jai-ts-mode-audit--count (concat jai-ts-mode-audit--group "/" status))
      (jai-ts-mode-audit--count (concat kind "/" status))
      (when (and targets suggested)
        ;; Completion can offer more overloads than a complete call accepts.
        (let* ((entries (jai-ts-mode-index-get name jai-ts-mode-audit--table))
               (locations (mapcar #'jai-ts-mode-audit--source
                                  (delq nil (mapcar #'jai-ts-mode-xref--source-item entries)))))
          (unless (seq-every-p (lambda (loc) (member loc locations)) targets)
            (error "Disagreeing targets for %s: %S vs %S" name targets locations))))
      (when (or (not (eq (and targets t) (and suggested t)))
                (and (not targets) (getenv "JAI_AUDIT_VERBOSE")))
        (princ (format "%s %s %s %s\n" status kind (jai-ts-mode-audit--location id) name))))))

(defun jai-ts-mode-audit--file (file query)
  (with-temp-buffer
    (insert-file-contents file)
    (setq buffer-file-name file default-directory (file-name-directory file))
    (delay-mode-hooks (jai-ts-mode))
    (let* ((root (treesit-buffer-root-node 'jai))
           (relative (file-relative-name file jai-ts-mode-jai-directory))
           (jai-ts-mode-audit--group (car (split-string relative "/")))
           (jai-ts-mode-audit--expected (jai-ts-mode-audit--enums root))
           (members (treesit-query-capture root query nil nil t))
           (jai-ts-mode-types--memo (unless jai-ts-mode-audit--expected
                                      (make-hash-table :test #'equal))))
      (when (treesit-node-check root 'has-error) (error "Parse error"))
      (jai-ts-mode-audit--count (concat "files/" jai-ts-mode-audit--group))
      (jai-ts-mode-audit--count "members" (length members))
      (dolist (id members)
        (condition-case err
            (jai-ts-mode-audit--member id)
          (error (jai-ts-mode-audit--count "errors")
                 (message "ERROR %s %S" (jai-ts-mode-audit--location id) err))))
      (jai-ts-mode-audit--count "files"))))

(defun jai-ts-mode-audit-run (directory)
  (let* ((gc-cons-threshold (max gc-cons-threshold (* 32 1024 1024)))
         (jai-ts-mode-jai-directory (file-name-as-directory (expand-file-name directory)))
         (query (treesit-query-compile 'jai '((member_expression member: (identifier) @id)
                                               (member_type member: (identifier) @id))))
         (files (cl-loop for dir in '("how_to" "modules" "examples")
                         append (directory-files-recursively (expand-file-name dir jai-ts-mode-jai-directory)
                                                             "\\.jai\\'"))))
    (unless files (error "No Jai SDK sources found"))
    (clrhash jai-ts-mode-audit--counts)
    (cl-loop for file in files for n from 1 do
             (when (zerop (% n 25)) (message "%d/%d %s" n (length files) file))
             (condition-case err
                 (jai-ts-mode-audit--file file query)
               (error (jai-ts-mode-audit--count "errors")
                      (message "ERROR %s %S" file err))))
    (dolist (key (sort (hash-table-keys jai-ts-mode-audit--counts) #'string<))
      (message "%s %d" key (gethash key jai-ts-mode-audit--counts)))
    (when (or (not (seq-every-p (lambda (name) (> (gethash name jai-ts-mode-audit--counts 0) 0))
                                '("014_enum_unary_dot.jai" "027_if_case.jai" "members")))
              (seq-some (lambda (key) (gethash key jai-ts-mode-audit--counts))
                        '("errors" "target-only" "completion-only")))
      (error "SDK audit failed"))))

(unless (and noninteractive (= (length command-line-args-left) 1))
  (error "Pass the root of a Jai SDK"))
(advice-add 'jai-ts-mode-doc-provider :before #'jai-ts-mode-audit--observe)
(unwind-protect (jai-ts-mode-audit-run (pop command-line-args-left))
  (advice-remove 'jai-ts-mode-doc-provider #'jai-ts-mode-audit--observe))
;;; sdk-audit.el ends here
