;;; jai-ts-mode-generic-test.el --- Mixed struct parameters -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'jai-ts-mode-inference-test)
(require 'jai-ts-mode-types)

(ert-deftest jai-ts-mode-generic-table ()
  "A nested entry uses the two caller types, never the callback or flag."
  (let ((source "K :: struct { key_field: int; } V :: struct { value_field: int; }
Table :: struct (Key: Type, Value: Type,
                 hash: (Key) -> u32 = null,
                 compare: (Key, Key) -> bool = null,
                 capacity: u32 = 70, refill := true) {
    count: int; Entry :: struct { key: Key; value: Value; } entries: []Entry;
}
main :: () { "))
    (dolist (args '("K, V" "K, V, my_hash" "K, V, null, null, 32, false"))
      (let ((prefix (concat source "t: Table(" args "); ")))
        (ert-info (args)
          (should (equal '("Entry" "count" "entries")
                         (jai-ts-mode-inference-test (concat prefix "t.| }"))))
          (should (equal '("key_field")
                         (jai-ts-mode-inference-test (concat prefix "t.entries[0].key.| }"))))
          (should (equal '("value_field")
                         (jai-ts-mode-inference-test (concat prefix "t.entries[0].value.| }")))))))
    (dolist (args '("K" "K, V, null, null, 32, false, 1" "K,,V"))
      (should-not (jai-ts-mode-inference-test (concat source "t: Table(" args "); t.| }"))))))

(ert-deftest jai-ts-mode-generic-value-slots ()
  (let ((source "N :: struct { wrong: int; } Item :: struct { good: int; }
Chunk :: struct (N: int, T: Type, flag := false) { items: [N]T; }
Size :: struct (N: int = 4) { count: int; }
main :: () { "))
    (dolist (args '("4, Item" "size, Item, true"))
      (should (equal '("good") (jai-ts-mode-inference-test
                                (concat source "s: Chunk(" args "); s.items[0].| }")))))
    (should (equal '("count") (jai-ts-mode-inference-test (concat source "s: Size(); s.| }"))))
    (should-not (jai-ts-mode-inference-test (concat source "s: Chunk(4); s.| }")))))

(ert-deftest jai-ts-mode-generic-default-origins ()
  "Omitted arguments use the library scope, explicit ones the caller."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; Item :: struct { caller: int; }
main :: (a: M.Bundle(), b: M.Bundle(Item), c: M.Bundle(Item, M.Other)) {
    a.value.|lib; b.value.|caller; c.value.|other; b.child.value.|caller; a.value.|lib;
}")
        ("modules/Lib.jai" . "Other :: struct { other: int; }
Bundle :: struct (T: Type = /* default */ Item, U: Type = T, W: Type = Wrap(U)) {
    value: U; child: W;
}
#scope_module Item :: struct { lib: int; }
Wrap :: struct (X: Type) { value: X; }"))
    (dolist (want '("lib" "caller" "other" "caller" "lib"))
      (should (equal (list want) (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-generic-invalid-defaults ()
  (dolist (params '("T: Type = T" "T: Type = U, U: Type = T" "T: Type /* = Wrong */"
                    "T: Type = Unknown" "T: Type = Wrong, N: int"))
    (ert-info (params)
      (should-not (jai-ts-mode-inference-test
                   (concat "Wrong :: struct { bad: int; } T :: Wrong;
G :: struct (" params ") { value: T; } main :: (g: G()) { g.value.| }"))))))

(ert-deftest jai-ts-mode-generic-default-shadowing ()
  (dolist (default '("A" "(A)" "#type *A"))
    (should (equal '("good") (jai-ts-mode-inference-test
                             (concat "A :: struct { bad: int; } main :: () {
A :: struct { good: int; } Outer :: struct { G :: struct (T: Type = " default
                                     ") { value: T; } } g: Outer.G(); g.value.| }")))))
  (should-not (jai-ts-mode-inference-test
               "N :: struct { wrong: int; } G :: struct (N: int, T: Type = N) { value: T; }
main :: () { g: G(4); g.value.| }")))

(ert-deftest jai-ts-mode-generic-nested-xref ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\"; K :: struct { key_field: int; }
V :: struct { value_field: int; }
main :: (t: Table(K, V)) { t.entries[0].value.value_field; }")
        ("modules/Lib.jai" . "Table :: struct (K: Type, V: Type, N: int = 3) {
Entry :: struct { key: K; value: V; }
entries: []Entry;
}"))
    (search-forward "entries[0].value")
    (dolist (target '(("value" "modules/Lib.jai") ("value_field" "app.jai")))
      (when (equal (car target) "value_field") (search-forward ".value_field"))
      (let ((defs (xref-backend-definitions 'jai-ts-mode (car target))))
        (should (length= defs 1))
        (let ((loc (xref-item-location (car defs))))
          (should (equal (expand-file-name (cadr target)) (xref-file-location-file loc)))
          (should (= 2 (xref-file-location-line loc))))))))

(provide 'jai-ts-mode-generic-test)
;;; jai-ts-mode-generic-test.el ends here
