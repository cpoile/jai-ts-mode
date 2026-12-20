;;; jai-ts-mode-factory-test.el --- Generic factory overloads -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-eldoc-test)

(ert-deftest jai-ts-mode-factory-explicit ()
  "Calls and inferred locals use the caller's type, including its pointer depth."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";
Item :: struct {}
pick :: (x: *Item) {}
pick :: (x: *M.Item) {}
pick :: (x: **Item) {}
main :: () {
    p := M.New(Item,, allocator=temp);
    pick(p);
    pick(M.New(T=M.Item));
    pick(M.New(*Item));
    pick(M.New(Missing));
}")
        ("modules/Lib.jai" . "Item :: struct {} T :: Item;
New :: ($T: Type, $initialize := true) -> *T {}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (dolist (line '(3 4 5))
        (search-forward "pick(") (backward-char)
        (should (equal (jai-ts-mode-test-targets "pick") (list (list "app.jai" line 0)))))
      (search-forward "pick(") (backward-char)
      (should (length= (jai-ts-mode-test-targets "pick") 3))
      (goto-char 1) (search-forward "pick ::") (beginning-of-line)
      (should (equal (jai-ts-mode-test-targets "pick" t) '(("app.jai" 8 4) ("app.jai" 11 4)))))))

(ert-deftest jai-ts-mode-factory-dependent ()
  "Follow the actual type argument of a table, even with non-type slots."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\";
A :: struct {} B :: struct {}
pick :: (x: *A) {}
pick :: (x: *B) {}
global: Table(int, B);
main :: (t: Table(int, A), open: Table, other: Other(B)) {
    ok, v := find(*global, 1);
    pick(*v);
    pick(pointer(*t, 1));
    p := pointer(key=1, table=*global);
    pick(p);
    pick(pointer(*open, 1));
    pick(pointer(*other, 1));
}")
        ("modules/Lib.jai" . "Table :: struct (Key: Type, Value: Type, N: int = 8) {}
Other :: struct (Value: Type) {}
find :: (table: *Table, key: table.Key) -> (success: bool, table.Value) {}
pointer :: (table: *Table, key: table.Key) -> *table.Value {}"))
    (dolist (line '(4 3 4 nil nil))
      (search-forward "pick(") (backward-char)
      (let ((defs (jai-ts-mode-test-targets "pick")))
        (if line (should (equal defs (list (list "app.jai" line 0))))
          (should (length= defs 2)))))))

(ert-deftest jai-ts-mode-factory-generics ()
  "Unwrap only proved pointers and matching struct patterns."
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct {} B :: struct {} T :: A;
pick :: (x: A) {}
pick :: (x: B) {}
Box :: struct (V: Type) {}
unbox :: (x: Box($T)) -> T {}
deref :: (x: *$T) -> T {}
copy :: (x: $T) -> T {}
main :: (a: A, b: B, box: Box(B), p: *B) {
    pick(copy(a)); pick(deref(p)); pick(deref(*a)); pick(unbox(box));
    pick(deref(a)); pick(copy(unknown)); pick(unbox(a));
}"))
    (dolist (line '(2 3 2 3 nil nil nil))
      (search-forward "pick(") (backward-char)
      (let ((defs (jai-ts-mode-test-targets "pick")))
        (if line (should (equal defs (list (list "app.jai" line 0))))
          (should (length= defs 2)))))))

(ert-deftest jai-ts-mode-factory-unproven ()
  "Never prefer globals over conditional member factories or conflicting results."
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct {} B :: struct {}
Owner :: struct { #if COND { New :: ($T: Type) -> *B {} } }
New :: ($T: Type) -> *T {}
alloc :: ($T: Type, b: bool) -> *T {}
alloc :: ($T: Type, b: string) -> *B {}
pick :: (x: *A) {} pick :: (x: *B) {}
main :: (using owner: Owner) {
    v := New(A); pick(v); pick(New(A)); pick(owner.New(A));
    pick(alloc(A, unknown)); pick(alloc(A)); pick(alloc(A, false, true));
}"))
    (dotimes (_ 6)
      (search-forward "pick(") (backward-char)
      (should (length= (jai-ts-mode-test-targets "pick") 2)))))

(ert-deftest jai-ts-mode-factory-promoted-type ()
  "A promoted type alias keeps its enclosing bindings over an unrelated global."
  (jai-ts-mode-test-project
      '(("app.jai" . "My_Bucket :: struct { wrong: int; }
Item :: struct { right: int; }
Bucket :: struct (U: Type) { data: U; }
Owner :: struct (E: Type) { My_Bucket :: Bucket(E); }
New :: ($T: Type) -> *T {}
pick :: (x: *My_Bucket) {}
pick :: (x: *Bucket(Item)) {}
main :: (using owner: Owner(Item)) {
    b := New(My_Bucket,, allocator);
    pick(b); b.data.|right;
}"))
    (search-forward "pick(") (backward-char)
    (should (equal (jai-ts-mode-test-targets "pick") '(("app.jai" 7 0))))
    (should (equal (jai-ts-mode-test-candidates) '("right"))))
  (jai-ts-mode-test-project
      '(("app.jai" . "Item :: struct { wrong: int; }
S :: struct { Item :: struct { other: int; } }
New :: ($T: Type) -> *T {}
main :: (using a: S, using b: S) { New(Item).| }"))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-factory-conditional-alias ()
  "A callback alias in an alternative branch has an unknown signature."
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct {} B :: struct {}
pick :: (x: *A) {} pick :: (x: *B) {}
Other :: ($T: Type) -> *B {}
#if FLAG { New :: ($T: Type) -> *T {} } else { New :: Other; }
main :: () { pick(New(A)); }"))
    (search-forward "pick(") (backward-char)
    (should (length= (jai-ts-mode-test-targets "pick") 2))))

(ert-deftest jai-ts-mode-factory-shadowed-module ()
  "A promoted field that shadows a module alias must not call that module."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";
A :: struct {} B :: struct {}
Owner :: struct { M: Nested; }
Nested :: struct { New :: ($T: Type) -> *B {} }
pick :: (x: *A) {} pick :: (x: *B) {}
main :: (using owner: Owner) { pick(M.New(A)); }")
        ("modules/Lib.jai" . "New :: ($T: Type) -> *T {}"))
    (search-forward "pick(") (backward-char)
    (should (length= (jai-ts-mode-test-targets "pick") 2))))

(provide 'jai-ts-mode-factory-test)
;;; jai-ts-mode-factory-test.el ends here
