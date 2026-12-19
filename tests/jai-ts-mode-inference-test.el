;;; jai-ts-mode-inference-test.el --- Inference regressions -*- lexical-binding: t; -*-
(require 'jai-ts-mode-completion-test)

(defun jai-ts-mode-inference-test (source)
  (with-temp-buffer
    (insert source)
    (delay-mode-hooks (jai-ts-mode))
    (sort (jai-ts-mode-test-candidates) #'string<)))

(ert-deftest jai-ts-mode-inference-promotion ()
  (should (equal (jai-ts-mode-inference-test
                  "V :: struct { x,y: int; } A :: V; B :: struct { using,only(x) a: *A; }
C :: struct { using b: B; } main :: (c: C) { c.| }") '("a" "b" "x")))
  (should (equal (jai-ts-mode-inference-test
                  "V :: struct { using next: *V; x: int; } main :: (v: V) { v.| }") '("next" "x")))
  (should-not (jai-ts-mode-inference-test "A :: B; B :: A; main :: (a: A) { a.| }")))

(ert-deftest jai-ts-mode-inference-alias-namespace ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; Alias :: M.T; S :: struct { using a: Alias; }
main :: (s: S) { copy := s; copy.inner.| }")
        ("modules/Lib.jai" . "T :: struct { inner: I; } I :: struct { found: int; }"))
    (should (equal '("found") (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-inference-direct-precedence ()
  (jai-ts-mode-test-project
      '(("app.jai" . "V :: struct { x: int; }\nS :: struct { using v: V; x: bool; }\nmain :: (s: S) { s.x; }"))
    (goto-char (point-max)) (search-backward "x;")
    (let ((items (xref-backend-definitions 'jai-ts-mode "x")))
      (should (length= items 1))
      (should (= 2 (xref-file-location-line (xref-item-location (car items))))))))

(provide 'jai-ts-mode-inference-test)
