;;; jai-ts-mode-local-module-test.el --- Local aliases and #run scopes -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-eldoc)

(ert-deftest jai-ts-mode-local-module-alias ()
  "A local alias has its own lexical identity and resolves qualified uses."
  (jai-ts-mode-test-project
      '(("app.jai" . "Lib :: #import \"Outer\";
run :: () {
    Lib :: #import \"Inner\";
    Lib.work();
    { Lib :: #import,file \"other.jai\"; Lib.work(); }
    Lib.wo\\  rk();
}
again :: () { Lib.work(); }")
        ("modules/Inner.jai" . "work :: () {}")
        ("modules/Outer.jai" . "work :: () {}")
        ("other.jai" . "work :: () {}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "Lib.work") (backward-char 5)
      (should (equal (jai-ts-mode-test-targets "Lib") '(("app.jai" 3 4))))
      (should (equal (jai-ts-mode-test-targets "Lib" t) '(("app.jai" 4 4) ("app.jai" 6 4))))
      (search-forward "work")
      (should (equal (jai-ts-mode-test-targets "work" t) '(("app.jai" 4 8) ("app.jai" 6 8))))
      (dolist (file '("Inner.jai" "other.jai" "Inner.jai" "Outer.jai"))
        (search-forward "();") (backward-char 3)
        (should (equal (jai-ts-mode-test-targets "work") (list (list file 1 0))))
        (forward-char 3)))))

(ert-deftest jai-ts-mode-local-module-multiple ()
  "Pair aliases with their own initializers and offer signatures for calls."
  (jai-ts-mode-test-project
      '(("app.jai" . "run :: () {
  A, B :: #import \"First\", #import \"Second\";
  B.make(5);
  x: B.Result;
  x.|;
}")
        ("modules/First.jai" . "make :: (wrong: int) -> Result {} Result :: struct { wrong: int; }")
        ("modules/Second.jai" . "make :: (value: int) -> Result {} Result :: struct { right: int; }"))
    (search-forward "B.make(")
    (let (text)
      (jai-ts-mode-eldoc (lambda (s) (setq text s)))
      (should (equal text "make :: (value: int) -> Result")))
    (should (equal (jai-ts-mode-test-candidates) '("right")))))

(ert-deftest jai-ts-mode-local-module-filtered-alias ()
  "Import filters affect bare names but leave the full alias accessible."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Outer\";
run :: () {
    using,only(work) Lib :: #import \"Inner\";
    work(); skip(); Lib.skip();
}")
        ("modules/Outer.jai" . "work :: () {}\nskip :: () {}")
        ("modules/Inner.jai" . "work :: () {}\nskip :: () {}"))
    (search-forward "work();") (backward-char 3)
    (should (equal (jai-ts-mode-test-targets "work") '(("Inner.jai" 1 0))))
    (search-forward "skip")
    (should (equal (jai-ts-mode-test-targets "skip") '(("Outer.jai" 2 0))))
    (search-forward "Lib.skip")
    (should (equal (jai-ts-mode-test-targets "skip") '(("Inner.jai" 2 0))))))

(ert-deftest jai-ts-mode-local-module-run-block ()
  "Local imports, variables and promotions do not leak out of #run."
  (jai-ts-mode-test-project
      '(("app.jai" . "X :: #run,host -> int {
    #import \"Lib\";
    using v: Item;
    value := read(field);
    return value;
}
#run {
    value := 5;
    print(value);
}
f :: () { read(field); }")
        ("modules/Lib.jai" . "Item :: struct { field: int; }\nread :: (n: int) -> int {}"))
    (search-forward "read")
    (should (equal (jai-ts-mode-test-targets "read") '(("Lib.jai" 2 0))))
    (search-forward "field")
    (should (equal (jai-ts-mode-test-targets "field") '(("Lib.jai" 1 17))))
    (search-forward "return value")
    (should (equal (jai-ts-mode-test-targets "value") '(("app.jai" 4 4))))
    (search-forward "print(value")
    (should (equal (jai-ts-mode-test-targets "value") '(("app.jai" 8 4))))
    (search-forward "read")
    (should-not (jai-ts-mode-test-targets "read"))
    (search-forward "field")
    (should-not (jai-ts-mode-test-targets "field"))))

(provide 'jai-ts-mode-local-module-test)
;;; jai-ts-mode-local-module-test.el ends here
