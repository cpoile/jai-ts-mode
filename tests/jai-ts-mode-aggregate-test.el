;;; jai-ts-mode-aggregate-test.el --- Parameterized and nested types -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'jai-ts-mode-inference-test)
(require 'jai-ts-mode-types)

(ert-deftest jai-ts-mode-aggregate-direct ()
  (let ((source "T :: struct { wrong: int; } V :: struct { found: int; }
Box :: struct (T: Type) { value: T; values: [] T; next: *Box(T); }
Pair :: struct (L: Type, R: Type) { first: L; second: R; }
box :: (v: $T) -> Box(T) {}
New :: ($T: Type) -> *T {}
main :: (b: Box(V), n: Box(Box(V)), v: V) { "))
    (should (equal '("T" "next" "value" "values")
                   (jai-ts-mode-inference-test (concat source "b.| }"))))
    (dolist (expr '("b.value" "b.next.next.value" "b.values[0]" "n.value.value"
                    "Box(V).value" "Box(V).{}.value" "New(Box(V)).value"
                    "Box(Pair(V, T)).value.first" "box(v).value" "box(box(v)).value.value"))
      (ert-info (expr)
        (should (equal '("found") (jai-ts-mode-inference-test (concat source expr ".| }"))))))
    (dolist (expr '("Box(V, T)" "Box(Unknown).value" "Box(V).values" "box(unknown).value"))
      (ert-info (expr)
        (should-not (jai-ts-mode-inference-test (concat source expr ".| }")))))))

(ert-deftest jai-ts-mode-aggregate-namespaces ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; V :: struct { caller: int; }
main :: (a: M.Box(V), b: M.Box(M.V)) { a.value.|caller; b.value.|library; a.fixed.|library; a.value.|caller; }")
        ("modules/Lib.jai" . "V :: struct { library: int; }
Box :: struct (T: Type) { value: T; fixed: V; }"))
    (dolist (field '("caller" "library" "library" "caller"))
      (should (equal (list field) (jai-ts-mode-test-candidates))))
    (let* ((module (jai-ts-mode-index-visible "M"))
           (box (car (gethash "Box" module)))
           (field (car (jai-ts-mode-types--members box))))
      (should (equal "T" (jai-ts-mode-entry-type field))))))

(ert-deftest jai-ts-mode-aggregate-nested-type-argument ()
  (let ((source "Outer :: struct { Inner :: struct { good: int; } field: Inner; }
Alias :: Outer; Loop :: Loop.Inner;
New :: ($T: Type) -> *T {}
main :: () { "))
    (dolist (expr '("Outer.Inner" "*Outer.Inner" "Alias.Inner"))
      (ert-info (expr)
        (should (equal '("good") (jai-ts-mode-inference-test
                                  (concat source "New(" expr ").| }"))))))
    (dolist (expr '("Outer.field" "Loop.Inner"))
      (should-not (jai-ts-mode-inference-test (concat source "New(" expr ").| }"))))))

(ert-deftest jai-ts-mode-aggregate-enclosing-types ()
  (let ((source "Inner :: struct { global: int; }
Outer :: struct {
    Inner :: struct { nested: int; }
    InnerAlias :: Inner;
    Child :: struct { sibling: Inner; alias: InnerAlias; }
    direct: Inner;
}
main :: (o: Outer, n: Outer.Child, a: Outer.InnerAlias) { "))
    (dolist (expr '("n.sibling" "n.alias" "a" "o.direct" "Outer.InnerAlias"))
      (ert-info (expr)
        (should (equal '("nested") (jai-ts-mode-inference-test (concat source expr ".| }"))))))
    ;; Explicit qualification cannot fall through to a sibling of Child.
    (should-not (jai-ts-mode-inference-test (concat source "x: Outer.Child.Inner; x.| }")))))

(ert-deftest jai-ts-mode-aggregate-qualified-parameter ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; V :: struct { Inner :: struct { good: int; } }
main :: (a: M.Box(V), missing: M.Box(Unknown)) { a.field.|good; missing.field.| }")
        ("modules/Lib.jai" . "T :: struct { Inner :: struct { wrong: int; } }
Box :: struct (T: Type) { field: T.Inner; }"))
    (should (equal '("good") (jai-ts-mode-test-candidates)))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-aggregate-stale-intermediate-type ()
  (dolist (expr '("alias" "variable"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "#load \"lib.jai\"; A :: struct { old: int; }
B :: struct { new: int; } main :: (alias: Alias) { " expr ". }"))
          ("lib.jai" . "Alias :: A; variable: A;"))
      (search-forward (concat expr "."))
      (let ((members (lambda ()
                       (let ((jai-ts-mode-index-typing t))
                         (jai-ts-mode-types-at-dot
                          (1- (point)) (jai-ts-mode-visible-locals (treesit-node-at (point) 'jai) (point)))))))
        (should (gethash "old" (funcall members)))
        (write-region "// moved\nAlias :: B; variable: B;" nil "lib.jai" nil 'silent)
        (should-not (gethash "old" (funcall members)))))))

(ert-deftest jai-ts-mode-aggregate-promoted-scope ()
  (let ((source "Inner :: struct { global: int; }
Outer :: struct { Inner :: struct { nested: int; } using a: Inner; }
Child :: struct { using item: Outer.Inner; }
Box :: struct (T: Type) { value: T; }
Wrapper :: struct { using box: Box(Inner); }
main :: (o: Outer, c: Child, w: Wrapper) { "))
    (should (equal '("Inner" "a" "nested") (jai-ts-mode-inference-test (concat source "o.| }"))))
    (should (equal '("item" "nested") (jai-ts-mode-inference-test (concat source "c.| }"))))
    (should (equal '("global") (jai-ts-mode-inference-test (concat source "w.value.| }"))))))

(provide 'jai-ts-mode-aggregate-test)
;;; jai-ts-mode-aggregate-test.el ends here
