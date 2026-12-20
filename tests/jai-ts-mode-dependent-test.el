;;; jai-ts-mode-dependent-test.el --- Dependent member types -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-inference-test)
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-dependent-results ()
  (let ((source "K :: struct { key: int; } V :: struct { val: int; }
Table :: struct (Key: Type, Value: Type = Key, N: int = 5) { field: Value; }
find :: (t: *Table, k: t.Key) -> (ok: bool, t.Value) {}
ptr :: (t: *Table) -> *t.Value {}
many :: (t: *Table) -> [] t.Value {}
pick :: (flag: bool, t: *Table, alt: *Table) -> t.Value {}
main :: () { a: Table(K, V); b: Table(K); k: K; "))
    (dolist (expr '("a.Value" "v: a.Value; v" "v: Table(K,V).Value; v"
                    "copy := a; v: copy.Value; v"
                    "ok, v := find(*a, k); v" "ptr(*a)" "ptr(*a)[0]"
                    "many(*a)[0]" "ptr(t = *a)" "pick(alt=*b, t=*a, flag=true)"
                    "pick(flag=true, *a, *b)" "v := ptr(*a); v"))
      (ert-info (expr)
        (should (equal '("val") (jai-ts-mode-inference-test (concat source expr ".| }"))))))
    (dolist (expr '("b.Value" "a.Key" "ptr(*b)" "v: b.Value; v"))
      (ert-info (expr)
        (should (equal '("key") (jai-ts-mode-inference-test (concat source expr ".| }"))))))
    (dolist (expr '("many(*a)" "ptr()" "ptr(unknown)" "ptr(*a)[0][0]" "a.N"
                    "ptr(t=*b, t=*a)" "ptr(,, t=*a)" "v: v.Value; v"))
      (ert-info (expr)
        (should-not (jai-ts-mode-inference-test (concat source expr ".| }")))))))

(ert-deftest jai-ts-mode-dependent-imported-results ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";
V :: struct { val: int; }
main :: () { t: M.Table(V); p := M.get(*t); p.|val; M.get(*t).val; }")
        ("modules/Lib.jai" . "V :: struct { wrong: int; }
Table :: struct (Value: Type) { data: Value; }
get :: (using t: *Table) -> *t.Value {}"))
    (should (equal '("val") (jai-ts-mode-test-candidates)))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "val")
      (should (equal '(("app.jai" 2 14)) (jai-ts-mode-test-targets "val")))
      (should (length= (jai-ts-mode-test-targets "val" t) 2)))))

(ert-deftest jai-ts-mode-dependent-unknown-arguments ()
  (let ((source "V :: struct { val: int; } W :: struct { wrong: int; }
t :: struct { Value :: W; } Value :: W;
Box :: struct (Value: Type = W) { data: Value; }
get :: (t: Box) -> t.Value {}
choose :: (t: Box, a: Box) -> t.Value {}
choose :: (t: Box, a: Box) -> a.Value {}
main :: (open: Box, a: Box(V), b: Box(W)) { "))
    (dolist (expr '("get(open)" "get()" "get(unknown)" "choose(a,b)" "open.Value"))
      (ert-info (expr)
        (should-not (jai-ts-mode-inference-test (concat source expr ".| }")))))
    (should (equal '("val") (jai-ts-mode-inference-test (concat source "choose(a,a).| }"))))))

(ert-deftest jai-ts-mode-dependent-wrapped-results ()
  (let ((source "V :: struct { Inner :: struct { good: int; } }
Box :: struct (T: Type) { value: T; }
read :: (b: Box) -> b.T.Inner {}
wrap :: (b: Box) -> Box(b.T) {}
main :: (b: Box(V)) { "))
    (dolist (expr '("read(b)" "wrap(b).value.Inner" "v: b.T.Inner; v"))
      (ert-info (expr)
        (should (equal '("good") (jai-ts-mode-inference-test (concat source expr ".| }"))))))))

(ert-deftest jai-ts-mode-dependent-shadowing ()
  (let ((source "V :: struct { good: int; } W :: struct { wrong: int; }
Box :: struct (Value: Type) { item: Value; }
T :: Box(W); t :: Box(W);
Outer :: struct { t: Box(V); foo: t.Value; }
first :: (s: $T) -> T.Value {}
pick :: (skip: int = 4, t: Box, flag: bool) -> t.Value {}
pick :: (skip: int = 4, t: Box, flag: string) -> W {}
main :: (a: Box(V), o: Outer) { "))
    (dolist (expr '("first(a)" "o.foo" "pick(t=a, true)" "pick(t=a, flag=true)"))
      (ert-info (expr)
        (should (equal '("good") (jai-ts-mode-inference-test (concat source expr ".| }"))))))))

(ert-deftest jai-ts-mode-dependent-cycles ()
  (dolist (decl '("g: Box(g.Value);" "g: Box(h.Value); h: Box(g.Value);" "g :: Box(g.Value);"))
    (should-not (jai-ts-mode-inference-test
                 (concat "Box :: struct (Value: Type) { item: Value; } " decl
                         " main :: () { g.Value.| }")))))

(ert-deftest jai-ts-mode-dependent-identical-overload-defaults ()
  (should (equal '("good") (jai-ts-mode-inference-test
                           "V :: struct { good: int; }
Outer :: struct { Box :: struct (T: Type = V) { val: T; } }
f :: (a: bool) -> Outer.Box {} f :: (a: string) -> Outer.Box {}
main :: () { f(unknown).val.| }"))))

(provide 'jai-ts-mode-dependent-test)
;;; jai-ts-mode-dependent-test.el ends here
