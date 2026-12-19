;;; jai-ts-mode-doc-test.el --- Optional source tools -*- lexical-binding: t; -*-
(require 'jai-ts-mode-index-test)

(ert-deftest jai-ts-mode-doc-overloads ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; main :: () { M.ru; }")
        ("modules/Lib.jai" . "// First.\nrun :: (v: int) -> int {}\n// Second.\nrun :: (s: string) {}"))
    (goto-char 1) (search-forward "M.ru")
    (let* ((result (jai-ts-mode-completion-at-point))
           (doc (plist-get (nthcdr 3 result) :company-doc-buffer)))
      (insert "n")
      (let ((text (with-current-buffer (funcall doc "run") (buffer-string))))
        (should (string-match-p "run :: (v: int) -> int\nFirst." text))
        (should (string-match-p "run :: (s: string)\nSecond." text))
        (should (string-match-p "Lib.jai" text))))))

(ert-deftest jai-ts-mode-doc-shadowing ()
  (with-temp-buffer
    (insert "value :: 1; main :: () {\n// Local value.\nvalue := 3;\nval; }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "val;") (forward-char 3)
    (let ((doc (plist-get (nthcdr 3 (jai-ts-mode-completion-at-point)) :company-doc-buffer)))
      (insert "u")
      (should (equal (with-current-buffer (funcall doc "value") (buffer-string))
                     "value := 3;\nLocal value.")))))

(ert-deftest jai-ts-mode-tools-toggle ()
  (with-temp-buffer
    (let ((jai-ts-mode-enable-tools nil)) (delay-mode-hooks (jai-ts-mode)))
    (should-not jai-ts-mode-tools-mode)
    (jai-ts-mode-tools-mode 1)
    (should (memq #'jai-ts-mode-eldoc eldoc-documentation-functions))
    (should (memq #'jai-ts-mode-completion-at-point completion-at-point-functions))
    (should (memq #'jai-ts-mode-xref-backend xref-backend-functions))
    (let ((jai-ts-mode-index-typing t)) (jai-ts-mode-index-visible))
    (jai-ts-mode-tools-mode -1)
    (should-not jai-ts-mode-index--snapshots)
    (should-not (memq #'jai-ts-mode-index--changed after-change-functions))
    (should-not (memq #'jai-ts-mode-eldoc eldoc-documentation-functions))
    (should-not (memq #'jai-ts-mode-completion-at-point completion-at-point-functions))
    (should-not (memq #'jai-ts-mode-xref-backend xref-backend-functions))))

(ert-deftest jai-ts-mode-doc-later-local ()
  (with-temp-buffer
    (insert "main :: (formal: int) { ru; run :: (x: int) {} }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "ru;") (forward-char 2)
    (let ((doc (plist-get (nthcdr 3 (jai-ts-mode-completion-at-point)) :company-doc-buffer)))
      (insert "n")
      (should (equal (with-current-buffer (funcall doc "formal") (buffer-string)) "formal: int"))
      (should (equal (with-current-buffer (funcall doc "run") (buffer-string)) "run :: (x: int)")))))

(provide 'jai-ts-mode-doc-test)
