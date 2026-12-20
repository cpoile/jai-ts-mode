;;; jai-ts-mode-operator-test.el --- Subscript read operators -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-operator-library
  "Bag :: struct (T: Type, N: int = 8) {}
Local :: struct { wrong: int; }
operator /* read */ *[] :: (using b: Bag, i: int) -> *b.T {}
operator []= :: (b: *Bag, i: int, value: Local) {}")

(ert-deftest jai-ts-mode-operator-dependent ()
  (dolist (expr '("b[0]" "alias[i]" "(b)[1]" "copy" "many[0][0]" "ptr.*[0]" "(<<ptr)[0]" "global[0]"))
    (ert-info (expr)
      (jai-ts-mode-test-project
          `(("main.jai" . ,(concat "#import \"Lib\";
Local :: struct { right: int; }
Alias :: Bag(Local); global: Bag(Local);
main :: (ptr: *Bag(Local), b: Bag(Local, 4), alias: Alias, i: int, many: Bag([]Local)) {
  copy := b[0]; " expr ".| }"))
            ("modules/Lib.jai" . ,jai-ts-mode-operator-library))
        (should (equal (jai-ts-mode-test-candidates) '("right")))))))

(ert-deftest jai-ts-mode-operator-overload-round-trip ()
  (jai-ts-mode-test-project
      '(("main.jai" . "#import \"Lib\"; #import \"Other\";
Item :: struct { right: int; }
main :: (a: Box(Item), b: Different) { a[0].right; b[0].other; a[1].right; }")
        ("modules/Lib.jai" . "Box :: struct (T: Type) {}
operator [] :: (b: $S/Box, i: int) -> S.T {}")
        ("modules/Other.jai" . "Different :: struct {}
Private :: struct { other: int; }
operator [] :: (d: Different, i: int) -> Private {}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "a[0].right")
      (should (equal (jai-ts-mode-test-targets "right") '(("main.jai" 2 17))))
      (should (length= (jai-ts-mode-test-targets "right" t) 2))
      (search-forward "b[0].other")
      (should (equal (jai-ts-mode-test-targets "other") '(("Other.jai" 2 20)))))))

(ert-deftest jai-ts-mode-operator-read-precedence ()
  (dolist (op '("operator [] :: (b: Bag, i: int) -> Item {}
operator *[] :: (b: Bag, i: int) -> *Other {}"
                "operator *[] :: (b: *Bag, i: int) -> *Item {}"))
    (jai-ts-mode-test-project
        `(("main.jai" . ,(concat "Bag :: struct {} Item :: struct { yes: int; }
Other :: struct { no: int; } " op " main :: (b: Bag) { b[0].| }")))
      (should (equal (jai-ts-mode-test-candidates) '("yes"))))))

(ert-deftest jai-ts-mode-operator-unresolved ()
  (dolist (op '("operator []= :: (b: *Bag, i: int, value: Item) {}"
                "operator *[] :: (b: Bag, i: int) -> Item {}"
                "operator [] :: (b: Other, i: int) -> Item {}"
                "operator [] :: (b: Bag, i: int) -> Item {}
operator [] :: (b: Bag, i: int) -> Other {}"
                "operator [] :: (b: Unknown, i: int) -> Item {}
operator *[] :: (b: Bag, i: int) -> *Other {}"
                "#scope_module operator [] :: (b: Bag, i: int) -> Item {}"))
    (ert-info (op)
      (jai-ts-mode-test-project
          `(("main.jai" . "#import \"Lib\"; main :: (b: Bag) { b[0].| }")
            ("modules/Lib.jai" . ,(concat "Bag :: struct {} Item :: struct { x: int; }
Other :: struct { y: int; } " op)))
        (should-not (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-operator-ordinary-indexing ()
  (dolist (expr '("bs[0]" "ptr[0]"))
    (jai-ts-mode-test-project
        `(("main.jai" . ,(concat "Bag :: struct { x: int; } Item :: struct { wrong: int; }
operator [] :: (b: Bag, i: int) -> Item {}
main :: (bs: []Bag, ptr: *Bag) { " expr ".| }")))
      (should (equal (jai-ts-mode-test-candidates) '("x"))))))

(ert-deftest jai-ts-mode-operator-completions ()
  (jai-ts-mode-test-project
      `(("main.jai" . "#import \"Lib\"; ordinary :: 0; main :: () { o| }")
        ("modules/Lib.jai" . ,jai-ts-mode-operator-library))
    (should (equal (jai-ts-mode-test-candidates) '("ordinary")))
    (let ((view (jai-ts-mode-index-view)))
      (should (jai-ts-mode-index-get "operator *[]" view))
      (should-not (member "operator *[]" (jai-ts-mode-index-names view))))))

(ert-deftest jai-ts-mode-operator-implicit-address ()
  (jai-ts-mode-test-project
      '(("main.jai" . "Box :: struct (T: Type) {} Item :: struct { right: int; }
operator *[] :: (b: *$S/Box, i: int) -> *S.T {}
main :: (b: Box(Item)) { b[0].| }"))
    (should (equal (jai-ts-mode-test-candidates) '("right")))))

(ert-deftest jai-ts-mode-operator-visible-overloads ()
  (dolist (source '("#import \"Lib\"; main :: (b: Bag(Item)) { b[0].| }"
                    "main :: () { #import \"Lib\"; b: Bag(Item); b[0].| }"))
    (jai-ts-mode-test-project
        `(("main.jai" . ,(concat "Unrelated :: struct {} Item :: struct { right: int; }
operator *[] :: (b: Unrelated, i: int) -> *Unrelated {} " source))
          ("modules/Lib.jai" . ,jai-ts-mode-operator-library))
      (should (equal (jai-ts-mode-test-candidates) '("right"))))))

(provide 'jai-ts-mode-operator-test)
;;; jai-ts-mode-operator-test.el ends here
