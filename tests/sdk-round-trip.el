;;; sdk-round-trip.el --- Optional navigation checks on a local Jai SDK -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;; Run in a fresh Emacs.  Only reads sources, never runs the compiler.

(require 'jai-ts-mode)
(require 'jai-ts-mode-xref)
(require 'project)
(require 'ert)

(defvar jai-ts-mode-sdk--full nil)

(defun jai-ts-mode-sdk--goto (location)
  "Visit the identifier at xref LOCATION."
  (goto-char (point-min))
  (forward-line (1- (xref-file-location-line location)))
  (forward-char (xref-file-location-column location)))

(defun jai-ts-mode-sdk--source (file)
  "Open FILE in a batch buffer without hooks or local configuration."
  (let ((enable-local-variables nil) (enable-local-eval nil)
        (auto-mode-alist nil))
    (with-current-buffer (find-file-noselect file)
      (unless (derived-mode-p 'jai-ts-mode) (delay-mode-hooks (jai-ts-mode)))
      (current-buffer))))

(defun jai-ts-mode-sdk--uses (name caller)
  "Independently locate all direct NAME applications in the example CALLER."
  (with-current-buffer (jai-ts-mode-sdk--source caller)
    (save-excursion
      (goto-char (point-min))
      (let ((case-fold-search nil) positions)
        (while (re-search-forward (concat "\\_<" (regexp-quote name) "\\_>[ \t]*(") nil t)
          (let ((pos (match-beginning 0)))
            (unless (save-excursion (nth 8 (syntax-ppss pos)))
              (push pos positions))))
        (nreverse positions)))))

(defun jai-ts-mode-sdk--check (name expected caller)
  "Check each reference to NAME against EXPECTED, including every use in CALLER."
  (let ((positions (jai-ts-mode-sdk--uses name caller))
        (seen nil)
        (hits (xref-backend-references 'jai-ts-mode name)))
    (dolist (item hits)
      (let* ((loc (xref-item-location item))
             (file (xref-file-location-file loc)))
        (with-current-buffer (jai-ts-mode-sdk--source file)
          (jai-ts-mode-sdk--goto loc)
          (when (file-equal-p file caller) (push (point) seen))
          (ert-info ((format "%s at %s:%d" name file (xref-file-location-line loc)))
            (should (= (point) (treesit-node-start (treesit-node-at (point) 'jai))))
            (should (= (length name) (xref-match-length item)))
            (should (equal name (xref-backend-identifier-at-point 'jai-ts-mode)))
            (should (equal (list expected)
                           (mapcar #'xref-item-location
                                   (xref-backend-definitions 'jai-ts-mode name))))))))
    (should positions)
    (should (equal positions (sort seen #'<)))
    (message "%s: %d exact round trips" name (length hits))))

(ert-deftest jai-ts-mode-sdk-table-round-trips ()
  "Use real example calls as an independent check against empty reference lists."
  (let* ((root (file-name-as-directory (expand-file-name jai-ts-mode-jai-directory)))
         (module (expand-file-name "modules/Hash_Table.jai" root))
         (example (expand-file-name "examples/hash_table_test.jai" root))
         (files (if jai-ts-mode-sdk--full
                    (cl-loop for dir in '("modules" "examples" "how_to")
                             append (directory-files-recursively (expand-file-name dir root)
                                                                 "\\.jai\\'"))
                  (list example)))
         (jai-ts-mode-reference-scope 'project)
         (case-fold-search nil))
    (should (file-readable-p example))
    ;; A distribution need not be a Git checkout.  Keep this check
    ;; deterministic by selecting the same importing files on every OS.
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
              ((symbol-function 'project-files) (lambda (&rest _) files)))
      (with-current-buffer (jai-ts-mode-sdk--source module)
        (dolist (name '("Table" "deinit" "table_resize" "table_add" "table_remove"))
          (goto-char 1)
          (re-search-forward (concat "^" name "[ \t]*::"))
          (beginning-of-line)
          (should (jai-ts-mode-declaration-name-p (treesit-node-at (point) 'jai)))
          (jai-ts-mode-sdk--check name (xref-make-file-location
                                       module (line-number-at-pos) 0) example))))))

(when (equal (car command-line-args-left) "--sdk-full")
  (pop command-line-args-left)
  (setq jai-ts-mode-sdk--full t))
(unless (= (length command-line-args-left) 1)
  (error "Pass the directory containing the Jai modules and examples"))
(setq jai-ts-mode-jai-directory (expand-file-name (pop command-line-args-left)))
(ert-run-tests-batch-and-exit "^jai-ts-mode-sdk-")
;;; sdk-round-trip.el ends here
