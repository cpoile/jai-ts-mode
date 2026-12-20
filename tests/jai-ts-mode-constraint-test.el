;;; jai-ts-mode-constraint-test.el --- Struct type restrictions -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-inference-test)
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-constraint-receivers ()
  (let ((source "V :: struct { good: int; } T :: struct { wrong: int; }
Table :: struct (Item: Type = V) { fixed: V; item: Item; }
main :: (t: * /* pointer */ $T/Table, a: []$A/Table, b: $B/Table(V), u: T) { "))
    (dolist (expr '("t.fixed" "t[0].fixed" "a[0].fixed" "b.item" "u.fixed" "T.fixed"))
      (ert-info (expr)
        (should (equal '("good") (jai-ts-mode-inference-test (concat source expr ".| }"))))))
    (dolist (expr '("t.item" "u.item" "T.item" "a" "a[0].item" "t[0][0]"))
      (ert-info (expr)
        (should-not (jai-ts-mode-inference-test (concat source expr ".| }")))))))

(ert-deftest jai-ts-mode-constraint-imports ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; Table :: struct { wrong: int; }
f :: (using t: *$T/M.Table) { t.count; consume(count); t.Item; t.fixed.|lib; }")
        ("modules/Lib.jai" . "Table :: struct (Item: Type) {
    count: int; fixed: Inner;
}
Inner :: struct { lib: int; }"))
    (search-forward "M.Table")
    (should (equal '(("Lib.jai" 1 0)) (jai-ts-mode-test-targets "Table")))
    (dotimes (_ 2)
      (search-forward "count")
      (should (equal '(("Lib.jai" 2 4)) (jai-ts-mode-test-targets "count"))))
    (search-forward "t.Item")
    (should (equal '(("Lib.jai" 1 17)) (jai-ts-mode-test-targets "Item")))
    (should (equal '("lib") (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-constraint-returns ()
  (let ((source "V :: struct { good: int; } Box :: struct (Item: Type) { item: Item; }
id :: (x: $T/Box) -> T {}
deref :: (x: * /* pointer */ $T/Box) -> T {}
element :: (x: *$T/Box) -> T.Item {}
main :: (b: Box(V)) { "))
    (dolist (expr '("id(b).item" "deref(*b).item" "element(*b)"))
      (ert-info (expr)
        (should (equal '("good") (jai-ts-mode-inference-test (concat source expr ".| }"))))))))

(ert-deftest jai-ts-mode-constraint-unknown ()
  (dolist (type '("$T" "$T/Unknown" "$T/.[A,B]" "$T/interface Matchable"))
    (ert-info (type)
      (should-not (jai-ts-mode-inference-test
                   (concat "T :: struct { wrong: int; } A :: T; B :: T; Matchable :: T; interfaceMatchable :: T;
main :: (v: " type ") { v.| }"))))))

(provide 'jai-ts-mode-constraint-test)
;;; jai-ts-mode-constraint-test.el ends here
