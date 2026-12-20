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
          (should (equal '("Entry" "Key" "Value" "capacity" "compare" "count" "entries"
                           "hash" "refill")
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
    (should (equal '("N" "count") (jai-ts-mode-inference-test (concat source "s: Size(); s.| }"))))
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

(ert-deftest jai-ts-mode-generic-named-arguments ()
  (let ((source "K :: struct { key: int; } V :: struct { val: int; }
Holder :: struct ($T: Type = K, $N: int = 3, U: Type = T, F := false) {
    items: [N]U;
}
main :: () { "))
    (dolist (args '("N = 5, T = V" "U=V" "T=K, 4, V, true" "K, U = V, N = 1"
                    "U = (V), N = -1" "N = 4 + 8, T = #type V" "V, 3, /* end */"
                    "N = max(3, 7), T = V" "V, 3, V, F = equal(\",\", \"(\")"))
      (ert-info (args)
        (should (equal '("val") (jai-ts-mode-inference-test
                                (concat source "h: Holder(" args "); h.items[0].| }"))))))
    (dolist (args '("N = 1" "F = true, N = 2" "K, 3," "N = 2, U = K, F = false"))
      (ert-info (args)
        (should (equal '("key") (jai-ts-mode-inference-test
                                (concat source "h: Holder(" args "); h.items[0].| }"))))))
    (dolist (args '("T=V, T=K" "K, T=V" "F=false, K" "X=K" "N=3, N=3"
                    "T=K,,F=true" "T=" "N=2, T=K, 4" "t=K"))
      (ert-info (args)
        (should-not (jai-ts-mode-inference-test (concat source "h: Holder(" args "); h.| }")))))))

(ert-deftest jai-ts-mode-generic-nested-arguments ()
  (let ((source "K :: struct { key: int; } V :: struct { val: int; }
Pair :: struct (T: Type, U: Type, N: int = 1) { first: T; second: U; }
Box :: struct (T: Type) { item: T; }
main :: () { "))
    (dolist (expr '("h: [size_of(V)] Box(V); h[0].item"
                    "h: [max(4, 6)]Box(T=V); h[0].item"
                    "Box(Pair(U=V, T=K)).item.second"
                    "Box(T=Pair(K, V, N=2)).item.second"
                    "Pair(T=Box(V), U=K).first.item"))
      (ert-info (expr)
        (should (equal '("val") (jai-ts-mode-inference-test (concat source expr ".| }"))))))))

(ert-deftest jai-ts-mode-generic-named-xref ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; N :: 7;
Local :: struct (N: int = 2) { data: [N]int; }
main :: () { a: M.Holder(N=3); b: Local(N=4); c :: M.Holder(N=5); d: M.Outer.Box(N=1); }")
        ("modules/Lib.jai" . "Holder :: struct (T: Type = int,
                  $N: int = 1) { values: [N]T; }
Outer :: struct { Box :: struct (N: int) { values: [N]int; } }"))
    (dolist (target '(("modules/Lib.jai" 2) ("app.jai" 2) ("modules/Lib.jai" 2)
                      ("modules/Lib.jai" 3)))
      (search-forward "(N=") (backward-char)
      (let ((hits (xref-backend-definitions 'jai-ts-mode "N")))
        (should (length= hits 1))
        (let ((loc (xref-item-location (car hits))))
          (should (equal (expand-file-name (car target)) (xref-file-location-file loc)))
          (should (= (cadr target) (xref-file-location-line loc))))))))

(ert-deftest jai-ts-mode-generic-bare-defaults ()
  "Bare variable types use defaults but bare procedure parameters are open."
  (let ((source "K :: struct { key: int; } T :: struct { unrelated: int; }
Holder :: struct (T: Type = K, N: int = 2) { items: [N]T; }
Outer :: struct { inner: Holder; }
global: Holder;
main :: (any: Holder, ptr: *Holder, fixed: Holder(), outer: Outer) { local: Holder; "))
    (dolist (name '("local" "global" "fixed" "outer.inner"))
      (ert-info (name)
        (should (equal '("key") (jai-ts-mode-inference-test
                                 (concat source name ".items[0].| }"))))))
    (dolist (name '("any" "ptr"))
      (should (equal '("N" "T" "items") (jai-ts-mode-inference-test (concat source name ".| }"))))
      (should-not (jai-ts-mode-inference-test (concat source name ".items[0].| }"))))))

(ert-deftest jai-ts-mode-generic-application-alias ()
  "An alias inside a struct captures its enclosing type arguments."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; V :: struct { val: int; }
My_Bucket :: struct { data: [4]Wrong; } Wrong :: struct { wrong: int; }
Alias :: M.Bucket(V, 4);
main :: (using b: M.Array(V, 10), a: Alias) {
  b.buckets[0].data[0].|val; a.data[0].|val; buckets[0].data[0].|val;
}")
        ("modules/Lib.jai" . "Bucket :: struct (T: Type, N: int) { data: [N]T; }
Array :: struct (type: Type, size: int) {
  My_Bucket :: Bucket(type, size);
  buckets: [..]*My_Bucket;
}"))
    (dotimes (_ 3)
      (should (equal '("val") (jai-ts-mode-test-candidates)))))
  (should-not (jai-ts-mode-inference-test
               "R :: struct { wrong: int; } make :: () -> R {}
A :: make(); main :: (a: A) { a.| }")))

(ert-deftest jai-ts-mode-generic-promoted-fields ()
  (let ((source "K :: struct { key: int; } V :: struct { val: int; }
Box :: struct (Item: Type, N: int = 4) { data: [N]Item; }
Outer :: struct (T: Type = K) { using inner: Box(T); }
main :: () { a: Outer; b: Outer(V); "))
    (should (equal '("key") (jai-ts-mode-inference-test (concat source "a.data[0].| }"))))
    (should (equal '("val") (jai-ts-mode-inference-test (concat source "b.data[0].| }")))))
  (should (equal '("T" "inner" "key") (jai-ts-mode-inference-test
                                   "K :: struct { key: int; }
Wrap :: struct (T: Type) { using inner: T; }
main :: (w: Wrap(Wrap(K))) { w.| }")))
  (should (equal '("T" "next" "x") (jai-ts-mode-inference-test
                                "Node :: struct (T: Type) { using next: *Node(T); x: T; }
main :: (n: Node(int)) { n.| }"))))

(ert-deftest jai-ts-mode-generic-reference-specializations ()
  "Keep distinct specializations separate when a reference scan reuses its cache."
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct { field: int; }
B :: struct { field: int; }
Box :: struct (T: Type = A, N: int = 2) { data: [N]T; }
main :: () { a: Box; b: Box(N=3, T=B); c: Box(N=3, T=A);
  a.data[0].field;
  b.data[0].field;
  c.data[0].field;
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (goto-char (point-min))
      (dolist (lines '((5 7) (6)))
        (search-forward "field:")
        (backward-char)
        (should (equal lines (mapcar (lambda (ref) (xref-file-location-line (xref-item-location ref)))
                                     (xref-backend-references 'jai-ts-mode "field"))))))))

(ert-deftest jai-ts-mode-generic-qualified-defaults ()
  (let ((source "K :: struct { good: int; } T :: struct { wrong: int; }
Box :: struct (V: Type) { item: V; }
Outer :: struct (T: Type = K) { Part :: Box(T); }
main :: () { x: Outer.Part; "))
    (dolist (expr '("x" "Outer.Part" "Outer().Part"))
      (should (equal '("good") (jai-ts-mode-inference-test (concat source expr ".item.| }")))))))

(ert-deftest jai-ts-mode-generic-promotion-budget ()
  (dolist (pair '(("" "") ("(T)" "(T)") ("(T)" "(int)")))
    (let ((source "G0 :: struct (T: Type = int) { x,y: T; }\n") (count 0)
          (expand (symbol-function 'jai-ts-mode-types--expand)))
      (dotimes (i 10)
        (setq source (concat source
                             (format "G%d :: struct (T: Type = int) {
  using,only(x) a: G%d%s; using,only(y) b: G%d%s;
}\n" (1+ i) i (car pair) i (cadr pair)))))
      (cl-letf (((symbol-function 'jai-ts-mode-types--expand)
                 (lambda (&rest args) (cl-incf count) (apply expand args))))
        (let ((names (jai-ts-mode-inference-test (concat source "main :: (g: G10(int)) { g.| }"))))
          (if (equal (car pair) (cadr pair))
              (progn (should (equal '("T" "a" "b" "x" "y") names))
                     (should (<= count 11)))
            (should (<= count 128))))))))

(ert-deftest jai-ts-mode-generic-specialized-qualifier ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; V :: struct { val: int; }
main :: () {
  a: M.Table(V).Entry;
  b: [] *M.Table() /* default */ .Entry;
  c: M.Table(N=4).Pair(Other=V).Entry;
  a.value.|val; b[0].value.|default_field; c.first.|default_field; c.second.|val;
}
inspect :: (d: M.Table(V).Pair.Entry) { d.second.|default_field; }")
        ("modules/Lib.jai" . "D :: struct { default_field: int; }
Table :: struct (T: Type = D, N: int = 3) {
  Entry :: struct { value: T; }
  Pair :: struct (Other: Type = D) {
    Entry :: struct { first: T; second: Other; }
  }
}"))
    (dolist (want '("val" "default_field" "default_field" "val" "default_field"))
      (should (equal (list want) (jai-ts-mode-test-candidates))))
    (goto-char (point-min))
    (dolist (target '(("Entry" 3) ("Pair" 4) ("Other" 4) ("Entry" 5)))
      (search-forward (car target))
      (let ((hits (xref-backend-definitions 'jai-ts-mode (car target))))
        (should (length= hits 1))
        (let ((loc (xref-item-location (car hits))))
          (should (equal (expand-file-name "modules/Lib.jai") (xref-file-location-file loc)))
          (should (= (cadr target) (xref-file-location-line loc))))))))

(ert-deftest jai-ts-mode-generic-qualifier-completion ()
  (dolist (expr '("G(int).|Entry" "G(int).|" "G(int).Pair(int).|Entry"))
    (should (member "Entry" (jai-ts-mode-inference-test
                             (concat "G :: struct (T: Type) {
  Entry :: struct { value: T; }
  Pair :: struct (U: Type) { Entry :: struct { first: T; second: U; } }
}
main :: () { a: " expr "; }"))))))

(ert-deftest jai-ts-mode-generic-qualifier-in-argument ()
  (let ((jai-ts-mode-types--memo (make-hash-table :test #'equal))
        (parse (symbol-function 'jai-ts-mode-types--parse-qualified)) (count 0))
    (cl-letf (((symbol-function 'jai-ts-mode-types--parse-qualified)
               (lambda (text) (cl-incf count) (funcall parse text))))
      (dotimes (_ 5)
        (should-not (jai-ts-mode-types--qualified-parts "Box(G(V).Entry)")))
      (should (= count 1))))
  (should (equal '("val") (jai-ts-mode-inference-test
                           "V :: struct { val: int; }
G :: struct (T: Type) { Entry :: struct { value: T; } }
Box :: struct (Item: Type) { item: Item; }
main :: () { a: Box(G(V).Entry); a.item.value.| }"))))

(provide 'jai-ts-mode-generic-test)
;;; jai-ts-mode-generic-test.el ends here
