;;; jai-ts-mode-context-test.el --- Context-dependent enum literals -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-xref)

(ert-deftest jai-ts-mode-context-enum-completion ()
  (dolist (source '("a: Color : .Red; a == .|;" "v: Color = .|" "v: Color : .|;" "c = .|" "c = .|;"
                    "c = /* comment */ .|" "c == .|;" "c != .|"
                    "s.color = .|;" "return .|;" "return .|"))
    (with-temp-buffer
      (insert "Color :: enum { Red; Green :: 2; } S :: struct { color: Color; }
f :: (c: Color, s: S) -> Color { " source " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source)
        (should (equal (sort (jai-ts-mode-test-candidates) #'string<) '("Green" "Red"))))))
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Colors\"; Color :: enum { Really; }
f :: () { c: M.Color; c = .Re|; }")
        ("modules/Colors.jai" . "Color :: enum { Red; Green; }"))
    (should (equal (jai-ts-mode-test-candidates) '("Red")))))

(ert-deftest jai-ts-mode-context-enum-rejects-unrelated-types ()
  (dolist (source '("v: S = .|;" "s = .|;" "v := .|;" "v: Missing = .|;"
                    "v: *Color = .|;" "ptr = .|;" "global_ptr = .|;" "s.ptr = .|;"
                    "call(c = .|);" "{ c: int; c = .|; }"))
    (with-temp-buffer
      (insert "Color :: enum { Red; } Red :: 1; global_ptr: *Color;
S :: struct { Red :: 2; ptr: *Color; }
f :: (c: Color, s: S, ptr: *Color) { " source " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should-not (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-context-enum-incomplete-statements ()
  (dolist (source '("c = .|; print(c); }" "v: Color = .|; print(c); }"
                    "return .|; print(c); }" "if (c == .|" "print(c != .|"
                    "return .|" "tmp := 0; return .|"))
    (with-temp-buffer
      (insert "Color :: enum { Red; } f :: (c: Color) -> Color { " source)
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should (equal (jai-ts-mode-test-candidates) '("Red"))))))
  (with-temp-buffer
    (insert "Color :: enum { Red; } f :: (c: Color) { call(c = .|")
    (delay-mode-hooks (jai-ts-mode))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-context-enum-navigation ()
  (jai-ts-mode-test-project
      '(("app.jai" . "Red :: 1;
Color :: enum { Red; }
Other :: enum { Red; }
f :: (Red: int, o: Other) -> Color {
    c: Color = .Red;
    c = .Red;
    o = .Red;
    print(Red);
    return .Red;
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (goto-char 1)
      (search-forward "Color = .Red")
      (let ((defs (xref-backend-definitions 'jai-ts-mode "Red")))
        (should (length= defs 1))
        (should (= 2 (xref-file-location-line (xref-item-location (car defs))))))
      (let ((refs (xref-backend-references 'jai-ts-mode "Red")))
        (should (equal '(5 6 9)
                       (mapcar (lambda (r) (xref-file-location-line (xref-item-location r))) refs)))))))

(provide 'jai-ts-mode-context-test)
;;; jai-ts-mode-context-test.el ends here
