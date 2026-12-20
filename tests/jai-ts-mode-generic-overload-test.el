;;; jai-ts-mode-generic-overload-test.el --- Struct argument overloads -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-eldoc-test)
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-generic-overload-source
  "A :: struct { wrong: int; }
B :: struct { right: int; }
S :: struct (T: Type) { field: T; }
pick :: (p: *A) -> A {}
pick :: (p: *B) -> B {}
main :: (s: S(B), a: S(A)) {
    pick(*s.field)")

(ert-deftest jai-ts-mode-generic-overload-field ()
  "Documentation, navigation and inferred results agree on the specialization."
  (jai-ts-mode-test-project
      `(("app.jai" . ,(concat jai-ts-mode-generic-overload-source ";\n    pick(*a.field);\n}")))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "pick(") (backward-char)
      (should (equal (jai-ts-mode-test-targets "pick") '(("app.jai" 5 0))))
      (should (equal (jai-ts-mode-doc-at-point) "pick :: (p: *B) -> B\napp.jai"))
      (search-forward "s.field")
      (let (text)
        (jai-ts-mode-eldoc (lambda (s &rest _) (setq text s)))
        (should (equal text "pick :: (p: *B) -> B")))
      (goto-char 1) (search-forward "pick :: (p: *B)") (beginning-of-line)
      (should (equal (jai-ts-mode-test-targets "pick" t) '(("app.jai" 7 4))))))
  (jai-ts-mode-test-project
      `(("app.jai" . ,(concat jai-ts-mode-generic-overload-source ".| }")))
    (should (equal (jai-ts-mode-test-candidates) '("right")))))

(ert-deftest jai-ts-mode-generic-overload-scopes ()
  "Resolve explicit arguments at the call site and defaults in their module."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";
Item :: struct {}
pick :: (p: *Item) {}
pick :: (p: *M.Item) {}
main :: (a: M.Box(), b: M.Box(T=Item), c: M.Box(U=*M.Item), d: M.Box) {
    pick(*a.field); pick(*b.field); pick(c.field); pick(*d.field);
}")
        ("modules/Lib.jai" . "Item :: struct {}
Box :: struct (T: Type = Item, U: Type = T) { field: U; }"))
    (dolist (line '(4 3 4 nil))
      (search-forward "pick(") (backward-char)
      (let ((defs (jai-ts-mode-test-targets "pick")))
        (if line (should (equal defs (list (list "app.jai" line 0))))
          (should (length= defs 2)))))))

(ert-deftest jai-ts-mode-generic-overload-specialized ()
  "Compare type arguments structurally, including aliases and nested applications."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";
Item :: struct {}
S :: struct (T: Type = Item) { field: T; }
Alias :: S(M.Item);
pick :: (p: *S(Item)) {}
pick :: (p: *S(M.Item)) {}
deep :: (x: S(S(Item))) {}
deep :: (x: S(S(M.Item))) {}
main :: (a: S(), b: S(T=M.Item), c: Alias, d: S(Alias)) {
    pick(*a); pick(*b); pick(*c); deep(d);
}")
        ("modules/Lib.jai" . "Item :: struct {}"))
    (dolist (line '(5 6 6 8))
      (let ((name (if (= line 8) "deep" "pick")))
        (search-forward (concat name "(")) (backward-char)
        (should (equal (jai-ts-mode-test-targets name) (list (list "app.jai" line 0))))))))

(ert-deftest jai-ts-mode-generic-overload-open ()
  "Preserve open formals and do not guess unresolved or shadowed arguments."
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct {} B :: struct {} T :: struct {}
S :: struct (T: Type = A) { field: T; }
pick :: (p: S(A)) {}
pick :: (p: S(B)) {}
pick :: (p: S) {}
pick :: (p: S(Missing)) {}
main :: (s: S(B), any: S, unknown: S(Missing)) {
    pick(s); pick(any); pick(unknown);
}
test :: (x: S(A), y: A) {}
test :: (x: S(T), y: $T) {}
run :: (s: S(A)) { test(s, unknown); }"))
    (search-forward "pick(") (backward-char)
    (should (equal (jai-ts-mode-test-targets "pick")
                   '(("app.jai" 4 0) ("app.jai" 5 0) ("app.jai" 6 0))))
    (dotimes (_ 2)
      (search-forward "pick(") (backward-char)
      (should (length= (jai-ts-mode-test-targets "pick") 4)))
    (search-forward "test(") (backward-char)
    (should (length= (jai-ts-mode-test-targets "test") 2))))

(ert-deftest jai-ts-mode-generic-overload-unknown-values ()
  "Unresolved, cyclic and value bindings cannot select a concrete overload."
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct {} B :: struct {} T :: A;
Box :: struct (T: Type = T) { field: T; }
Sized :: struct (T: Type, count: int) {}
pick :: (x: A) {} pick :: (x: B) {}
size :: (x: Sized(A, 1)) {} size :: (x: Sized(B, 1)) {}
main :: (a: Box(), b: Box(Missing), c: Sized(A, 1)) {
    pick(a.field); pick(b.field); size(c);
}"))
    (dolist (name '("pick" "pick" "size"))
      (search-forward (concat name "(")) (backward-char)
      (should (length= (jai-ts-mode-test-targets name) 2)))))

(ert-deftest jai-ts-mode-generic-overload-specialized-operator ()
  "Use the same type identity for explicit and implicit pointer operands."
  (dolist (op '("[] :: (x: " "*[] :: (x: *"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "A :: struct { wrong: int; } B :: struct { right: int; }
S :: struct (T: Type) {}
operator " op "S(A), i: int) -> *A {}
operator " op "S(B), i: int) -> *B {}
main :: (s: S(B)) { s[0].| }")))
      (should (equal (jai-ts-mode-test-candidates) '("right"))))))

(ert-deftest jai-ts-mode-generic-overload-expansion-limit ()
  "Bound the work of repeated type aliases in a single operand."
  (let ((source "A :: struct {} Triple :: struct (T: Type, U: Type, V: Type) {}
G0 :: A;\n")
        (count 0)
        (resolve (symbol-function 'jai-ts-mode-types--nominal-struct)))
    (dotimes (i 5)
      (setq source (concat source (format "G%d :: Triple(G%d, G%d, G%d);\n" (1+ i) i i i))))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat source "pick :: (x: Triple) {} pick :: (x: A) {}
main :: (s: G5) { pick(s); }")))
      (search-forward "pick(") (backward-char)
      (cl-letf (((symbol-function 'jai-ts-mode-types--nominal-struct)
                 (lambda (&rest args) (cl-incf count) (apply resolve args))))
        (should (length= (jai-ts-mode-test-targets "pick") 1))
        (should (<= count 130))))))

(ert-deftest jai-ts-mode-generic-overload-later-parameter ()
  "A later generic binding in the signature masks an unrelated global."
  (dolist (later '("y: $T" "$T: Type"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "A :: struct { wrong: int; } B :: struct {} T :: A;
S :: struct (T: Type) { field: T; }
pick :: (x: S(A)) {} pick :: (x: S(B)) {}
read :: (x: A) {} read :: (x: B) {}
main :: (s: S(T), " later ") { pick(s); read(s.field); s.field.| }")))
      (dolist (name '("pick" "read"))
        (search-forward (concat name "(")) (backward-char)
        (should (length= (jai-ts-mode-test-targets name) 2)))
      (should-not (jai-ts-mode-test-candidates)))))

(provide 'jai-ts-mode-generic-overload-test)
;;; jai-ts-mode-generic-overload-test.el ends here
