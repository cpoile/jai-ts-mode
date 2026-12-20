;;; jai-ts-mode-overlay-test.el --- Overlaid struct fields -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-inference-test)
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-overlay-members ()
  (let ((source "Pair :: struct { left, right: int; }
Row :: struct (T: Type) {
  first, second: int;
  #overlay (first) #as pair: Pair;
  #overlay (first) rows: [2] T;
  #if ENABLE { #overlay (second) alternate: T; }
  #overlay (first) using named: Pair;
}
main :: (r: Row(Pair)) { "))
    (should (equal '("T" "alternate" "first" "left" "named" "pair" "right" "rows" "second")
                   (jai-ts-mode-inference-test (concat source "r.| }"))))
    (dolist (expr '("r.pair" "r.rows[0]" "r.alternate" "r.named"))
      (ert-info (expr)
        (should (equal '("left" "right")
                       (jai-ts-mode-inference-test (concat source expr ".| }"))))))))

(ert-deftest jai-ts-mode-overlay-round-trip ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"lib.jai\";\nview :: 0;\nmain :: (p: Point) { p.view; }")
        ("lib.jai" . "Point :: struct {
  x, y: float;
  // The two coordinates.
  #overlay (x) view: [2] float;
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "p.view")
      (should (equal '(("lib.jai" 4 15)) (jai-ts-mode-test-targets "view")))
      (let ((doc (plist-get (nthcdr 3 (jai-ts-mode-completion-at-point)) :company-doc-buffer)))
        (should (string-search "The two coordinates."
                               (with-current-buffer (funcall doc "view") (buffer-string)))))
      (with-current-buffer (find-file-noselect "lib.jai")
        (jai-ts-mode)
        (goto-char 1) (search-forward "view")
        (should (equal '(("lib.jai" 4 15)) (jai-ts-mode-test-targets "view")))
        (should (equal '(("app.jai" 3 23)) (jai-ts-mode-test-targets "view" t)))))))

(ert-deftest jai-ts-mode-overlay-anchor ()
  (jai-ts-mode-test-project
      '(("app.jai" . "y :: 1;
Point :: struct {
  x, y: float;
  #overlay (y) other: float;
  #overlay (y) another: float;
}
main :: (p: Point) { p.y; }
Other :: struct { y: float; #overlay (y) field: float; }"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "(y")
      (should (equal '(("app.jai" 3 5)) (jai-ts-mode-test-targets "y")))
      (should (equal '(("app.jai" 4 12) ("app.jai" 5 12) ("app.jai" 7 23)) (jai-ts-mode-test-targets "y" t))))))

(ert-deftest jai-ts-mode-overlay-anonymous-anchor ()
  (jai-ts-mode-test-project
      '(("app.jai" . "S :: struct {
  x: int;
  field: struct {
    x: int;
    #overlay (x) y: int;
  };
}"))
    (search-forward "(x")
    (should (equal '(("app.jai" 4 4)) (jai-ts-mode-test-targets "x")))))

(provide 'jai-ts-mode-overlay-test)
;;; jai-ts-mode-overlay-test.el ends here
