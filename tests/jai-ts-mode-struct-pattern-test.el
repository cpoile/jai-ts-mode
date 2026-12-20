;;; jai-ts-mode-struct-pattern-test.el --- Bind struct patterns -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-inference-test)
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-struct-pattern-return ()
  "Substitute the actual type slot, respecting names, aliases and pointers."
  (let ((source "Item :: struct { good: int; } T :: struct { wrong: int; }
Box :: struct (Element: Type = Item) { field: Element; }
Alias :: Box(Item);
Pair :: struct (Left: Type, Right: Type) {}
unbox :: (box: Box($T)) -> T {}
ptr :: (box: *Box($T)) -> *T {}
second :: (p: Pair($A, $T)) -> T {}
wrapped :: (box: Box($T)) -> Box(T) {}
main :: (b: Box(Item), a: Alias, d: Box(), p: Pair(Right=Item, Left=T), nested: Box(Box(Item))) { "))
    (dolist (expr '("unbox(b)" "unbox(box = a)" "unbox(d)" "ptr(*b)" "ptr(*b)[0]"
                    "second(p)" "wrapped(b).field" "unbox(nested).field"
                    "unbox(nested.field)" "v := unbox(b); v"))
      (ert-info (expr)
        (should (equal '("good") (jai-ts-mode-inference-test (concat source expr ".| }"))))))))

(ert-deftest jai-ts-mode-struct-pattern-import ()
  "Use the procedure's struct and the caller's argument, even across modules."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";
Item :: struct { good: int; }
Box :: struct (Element: Type) {}
main :: (b: M.Box(Item), wrong: Box(Item)) {
    M.unbox(b).|good; M.unbox(wrong).|unknown; M.unbox(b).good;
}")
        ("modules/Lib.jai" . "Item :: struct { wrong: int; } T :: Item;
Box :: struct (Element: Type) {}
unbox :: (b: Box($T)) -> T {}"))
    (should (equal (jai-ts-mode-test-candidates) '("good")))
    (should-not (jai-ts-mode-test-candidates))
    (search-forward ".good")
    (let ((jai-ts-mode-reference-scope 'application))
      (should (equal (jai-ts-mode-test-targets "good") '(("app.jai" 2 17))))
      (should (length= (jai-ts-mode-test-targets "good" t) 2)))))

(ert-deftest jai-ts-mode-struct-pattern-unresolved ()
  "Unproven applications and ambiguous patterns cannot fall through to T."
  (let ((source "Item :: struct { good: int; } T :: struct { wrong: int; }
Box :: struct (X: Type = Item) {} Other :: struct (X: Type) {}
Pair :: struct (A: Type, B: Type) {}
Value :: struct (X: int) {}
unbox :: (b: Box($T)) -> T {}
repeated :: (p: Pair($T, $T)) -> T {}
before :: (a: $T, b: Box($T)) -> T {}
after :: (b: Box($T), a: $T) -> T {}
other :: (p: Pair($A, $T), a: $A) -> T {}
extra :: (b: Box($T), n: int) -> T {}
value :: (v: Value($T)) -> T {}
main :: (any: Box, wrong: Other(Item), p: Pair(T, Item), v: Value(2),
         missing: Box(Missing), b: Box(Item)) { "))
    (dolist (expr '("unbox(any)" "unbox(wrong)" "unbox(missing)" "unbox(*b)"
                    "unbox()" "unbox(unknown)" "unbox(b)[0]" "repeated(p)" "value(v)"
                    "before(p, b)" "after(b, p)" "other(p, b)" "extra(b)" "extra(b, false)"))
      (ert-info (expr)
        (should-not (jai-ts-mode-inference-test (concat source expr ".| }")))))))

(ert-deftest jai-ts-mode-struct-pattern-shadowing ()
  "Unbound caller parameters and disagreeing overloads remain unknown."
  (let ((source "T :: struct { wrong: int; } Item :: struct { good: int; }
Box :: struct (E: Type) {} Pair :: struct (L: Type, R: Type) {}
get :: (x: Box($T)) -> T {}
pick :: (p: Pair($T, $U), flag: bool) -> T {}
pick :: (p: Pair($U, $T), flag: string) -> T {}
main :: (b: Box(T), y: $T, p: Pair(Item, T)) { "))
    (dolist (expr '("get(b)" "pick(p, unknown)" "pick(p, \"text\")"))
      (should-not (jai-ts-mode-inference-test (concat source expr ".| }"))))
    (should (equal '("good") (jai-ts-mode-inference-test
                              (concat source "pick(p, true).| }"))))))

(provide 'jai-ts-mode-struct-pattern-test)
;;; jai-ts-mode-struct-pattern-test.el ends here
