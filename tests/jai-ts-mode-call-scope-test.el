;;; jai-ts-mode-call-scope-test.el --- Module scope across calls -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-call-scope-promoted-module ()
  "Resolve promoted and qualified calls in the same declaration scope."
  (jai-ts-mode-test-project
      '(("app.jai" . "Color :: enum { Red; }
A :: struct { wrong: bool; }
f :: () {
    using,only(paint,make,pick,Box) L :: #import \"Lib\";
    choose :: (local: A) {}
    choose :: (foreign: L.A) {}
    a: L.A;
    L.paint(.Red); paint(.Red);
    L.pick(a); pick(a);
    choose(L.make()); choose(make());
    value := make(); x := value.right;
    a1: L.Box(.Red); a2: Box(c = .Red);
}")
        ("modules/Lib/module.jai" . "#load \"api.jai\"; #load \"impl.jai\";")
        ("modules/Lib/api.jai" . "paint :: (color: Color) {}
make :: () -> A {}
pick :: (a: A) {}
pick :: (b: B) {}
Box :: struct(c: Color) {}")
        ("modules/Lib/impl.jai" . "#scope_module
Color :: enum { Red; }
#scope_export
A :: struct { right: bool; }
B :: struct {}"))
    (search-forward "a: L.A;")
    (dotimes (_ 2)
      (search-forward ".Red")
      (should (equal (jai-ts-mode-test-targets "Red") '(("impl.jai" 2 16)))))
    (dotimes (_ 2)
      (search-forward "pick")
      (should (equal (jai-ts-mode-test-targets "pick") '(("api.jai" 3 0)))))
    (dotimes (_ 2)
      (search-forward "choose")
      (should (equal (jai-ts-mode-test-targets "choose") '(("app.jai" 6 4)))))
    (search-forward "right")
    (should (equal (jai-ts-mode-test-targets "right") '(("impl.jai" 4 14))))
    (dotimes (_ 2)
      (search-forward ".Red")
      (should (equal (jai-ts-mode-test-targets "Red") '(("impl.jai" 2 16)))))))

(ert-deftest jai-ts-mode-call-scope-promoted-type ()
  "A single promoted type supplies an explicit argument, a value masks it."
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct { wrong: bool; }
make :: ($T: Type) -> T {}
f :: () {
    using,only(A) L :: #import \"Lib\";
    a := make(L.A).|; b := make(A).|;
}
g :: () {
    using,only(A) M :: #import \"Values\";
    c := make(A).|;
}")
        ("modules/Lib.jai" . "A :: struct { right: bool; }")
        ("modules/Values.jai" . "A: int;"))
    (dotimes (_ 2) (should (equal (jai-ts-mode-test-candidates) '("right"))))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-call-scope-type-arguments ()
  "The promoted constructor and its type arguments have different scopes."
  (jai-ts-mode-test-project
      '(("app.jai" . "Item :: struct { local: bool; }
make :: ($T: Type) -> T {}
f :: () {
    using,only(Box, Value) L :: #import \"Lib\";
    pick :: (a: L.Box(Item)) {}
    pick :: (b: L.Box(L.Item)) {}
    pick(make(Box(Item)));
    pick(make(Box(L.Item)));
    a := make(Box(Item)).value.|;
    b := make(Box(L.Item)).value.|;
    c := make(Value).|;
}")
        ("modules/Lib.jai" . "Item :: struct { foreign: int; }
Box :: struct(T: Type) { value: T; }
Value :: Item.{};"))
    (dolist (line '(5 6))
      (search-forward "pick(make")
      (backward-char 5)
      (should (equal (jai-ts-mode-test-targets "pick") (list (list "app.jai" line 4)))))
    (should (equal (jai-ts-mode-test-candidates) '("local")))
    (should (equal (jai-ts-mode-test-candidates) '("foreign")))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-call-scope-alias-after-edit ()
  "Moving an aggregate below a changed body must preserve a promoted alias."
  (jai-ts-mode-test-project
      '(("app.jai" . "make :: ($T: Type) -> T {}
f :: () { using s: S; v := make(Alias); v.fi; }
S :: struct { Inner :: struct { first: int; } Alias :: Inner; }"))
    (search-forward "v.fi")
    (dotimes (_ 2)
      (let ((cap (jai-ts-mode-completion-at-point)))
        (should (equal (all-completions "fi" (nth 2 cap)) '("first"))))
      (save-excursion (backward-char 4) (insert (make-string 46 ?\s))))))

(provide 'jai-ts-mode-call-scope-test)
;;; jai-ts-mode-call-scope-test.el ends here
