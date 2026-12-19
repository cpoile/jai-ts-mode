;;; jai-ts-mode-completion-filter-test.el --- Substring completion checks -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-completion)

(ert-deftest jai-ts-mode-completion-filter-sequence ()
  (jai-ts-mode-test-project
      '(("app.jai" . "sprint :: 1; isprint :: 2; Spin :: 3; foo :: 4; Xport :: 5;"))
    (let* ((view (jai-ts-mode-index-view))
           (names (jai-ts-mode-index-names view))
           (table (jai-ts-mode-index-completion-table view nil))
           (completion-ignore-case t))
      ;; A frontend may sort the result or splice a base size onto its tail.
      (let ((completion-regexp-list '("sp")))
        (nconc (all-completions "" table) 0))
      (cl-letf (((symbol-function 'jai-ts-mode-index-names)
                 (lambda (_) (ert-fail "Rescanned all names for a longer literal"))))
        (let ((completion-regexp-list '("spr")))
          (should (equal (all-completions "" table) (all-completions "" names)))))
      (dolist (filters '(("sp") ("spr") ("sprint") ("sprintx") ("sprintxy")
                         ("sp") ("sp" "in") ("sp\\|foo") ("s.*nt") ("") nil))
        (let ((completion-regexp-list filters))
          (should (equal (all-completions "" table) (all-completions "" names)))
          (should (equal (all-completions "" table (lambda (s) (= (length s) 4)))
                         (all-completions "" names (lambda (s) (= (length s) 4)))))))
      (let ((completion-regexp-list '("sp")))
        (should (member "Spin" (all-completions "" table)))
        (let ((completion-ignore-case nil))
          (should-not (member "Spin" (all-completions "" table))))
        (should (member "Spin" (all-completions "" table)))
        ;; A custom case table can add a match even for the same query.
        (with-temp-buffer
          (let ((custom (copy-case-table (current-case-table))))
            (set-case-syntax-pair ?X ?s custom)
            (set-case-table custom))
          (should (member "Xport" (all-completions "" names)))
          (should (equal (all-completions "" table) (all-completions "" names))))))))

(ert-deftest jai-ts-mode-completion-filter-respects-scope ()
  (jai-ts-mode-test-project
      '(("app.jai" . "sprint :: 1; f :: () { sp; }"))
    (let* ((jai-ts-mode-index-typing t)
           (view (jai-ts-mode-index-view))
           (old (jai-ts-mode-index-completion-table view '(("spring") ("sprint"))))
           (new (jai-ts-mode-index-completion-table view '(("spray"))))
           (completion-regexp-list '("sp")))
      (should (equal (all-completions "" old) '("spring" "sprint")))
      (setq completion-regexp-list '("spr"))
      (should (equal (all-completions "" new) '("spray" "sprint")))
      (goto-char (point-min))
      (search-forward "sprint")
      (replace-match "sprout")
      (let ((edited (jai-ts-mode-index-completion-table (jai-ts-mode-index-view) nil)))
        (should (equal (all-completions "" edited) '("sprout"))))
      (should (equal (all-completions "" old) '("spring" "sprint"))))))

(provide 'jai-ts-mode-completion-filter-test)
;;; jai-ts-mode-completion-filter-test.el ends here
