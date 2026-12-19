;;; jai-ts-mode-polymorphism-test.el --- Direct type substitutions -*- lexical-binding: t; -*-

(require 'jai-ts-mode-call)
(require 'jai-ts-mode-inference-test)

(ert-deftest jai-ts-mode-polymorphism-explicit-type ()
  (dolist (expr '("M.New(V)" "M.New(T = V)" "M.New(*V)[0][0]" "M.New((Alias))"
                  "M.New(*[]V)[0][0][0]" "M.New(*[4]V)[0][0][0]"
                  "M.New(#type *[]V)[0][0][0]"
                  "M.New([]V)[0][0]" "M.NewArray(5, V)[0]"
                  "M.NewArray(T = V, count = 5)[0]" "items[0]"))
    (ert-info (expr)
      (jai-ts-mode-test-project
          `(("app.jai" . ,(concat "M :: #import \"Lib\"; V :: struct { correct: int; } Alias :: V;
main :: () { items, base := M.NewArray(5, V); " expr ".| }"))
            ("modules/Lib.jai" . "T :: struct { wrong: int; } V :: struct { also_wrong: int; }
New :: ($T: Type, $initialize := true) -> *T {}
NewArray :: (count: s64, $T: Type, $initialize := true) -> (result: [] T, base: *void) {}"))
        (should (equal '("correct") (jai-ts-mode-test-candidates)))))))

(ert-deftest jai-ts-mode-polymorphism-qualified-type ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; main :: () { M.New(M.Sub.V).| }")
        ("modules/Lib.jai" . "Sub :: #import \"Nested\"; New :: ($T: Type) -> *T {}")
        ("modules/Nested.jai" . "V :: struct { nested: int; }"))
    (should (equal '("nested") (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-polymorphism-overload-branches ()
  ;; At each level, both overloads can reach the same argument with
  ;; different pointer depths.  Their descendants should share results.
  (let ((expr "v") (levels 12) (calls 0) (fn (symbol-function 'jai-ts-mode-call-generic)))
    (dotimes (_ levels) (setq expr (concat "f(" expr ", unknown)")))
    (cl-letf (((symbol-function 'jai-ts-mode-call-generic)
               (lambda (&rest args) (cl-incf calls) (apply fn args))))
      (should (equal '("x")
                     (jai-ts-mode-inference-test
                      (concat "V :: struct { x: int; } f :: (v: $T, a: bool) -> T {}
f :: (v: **$T, a: string) -> T {} main :: (v: " (make-string (* 2 levels) ?*)
                              "V) { " expr ".| }"))))
      (should (<= calls (* levels (1+ levels)))))))

(ert-deftest jai-ts-mode-polymorphism-pointer-and-slice ()
  (dolist (expr '("first(vs)" "copy(vs)[0]" "resize(vs)[0]" "pop(*vs)"
                  "deref(*v)" "deref(ptr)" "ptr.*" "(<<ptr)" "local"))
    (ert-info (expr)
      (should (equal '("correct")
                     (jai-ts-mode-inference-test
                      (concat "T :: struct { wrong: int; } V :: struct { correct: int; }
first :: (xs: [] $T) -> T {}
copy :: (xs: [] $T) -> [] T {}
copy :: (dest: *[..] $T, source: [] T) {}
resize :: (xs: [] $T) -> [..] T {}
pop :: (xs: *[] $T) -> T {}
deref :: (ptr: * $T) -> T {}
main :: (v: V, ptr: *V, vs: []V) { local := <<ptr; " expr ".| }")))))))

(ert-deftest jai-ts-mode-polymorphism-unknown-bindings ()
  (let ((source "T :: struct { unrelated: int; } V :: struct { correct: int; }
New :: ($T: Type) -> *T {}
first :: (xs: [] $T) -> T {}
copy :: (xs: [] $T) -> [] T {}
unbox :: (b: Box($T)) -> T {}
concrete :: (x: $Thing) -> T {}
main :: (v: V, vs: []V, b: Box(V)) { "))
    (dolist (expr '("New()" "New(unknown)" "New(v)" "New(T = v)" "New(V.{})"
                    "New(*[]V)[0][0]" "first()" "copy(vs)" "unbox(b)"))
      (ert-info (expr)
        (should-not (jai-ts-mode-inference-test (concat source expr ".| }")))))
    (should (equal '("unrelated")
                   (jai-ts-mode-inference-test (concat source "concrete(vs).| }"))))))

(provide 'jai-ts-mode-polymorphism-test)
;;; jai-ts-mode-polymorphism-test.el ends here
