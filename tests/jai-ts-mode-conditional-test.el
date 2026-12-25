;;; jai-ts-mode-conditional-test.el --- Conditional aggregate members -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-inference-test)
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-conditional-members ()
  (let ((source "A :: struct { good: int; } B :: struct { other: int; }
S :: struct (T: Type, enabled := true) {
  #if enabled { first, second: T; #if FLAG { inner: T; } else tail: B; }
  else #if ALT third: T; else { using promoted: B; }
  #if C { Nested :: struct { private: int; } work :: () { hidden := 7; } }
}
main :: (s: S(A)) { "))
    (should (equal '("Nested" "T" "enabled" "first" "inner" "other" "promoted" "second" "tail" "third" "work")
                   (jai-ts-mode-inference-test (concat source "s.| }"))))
    (dolist (name '("first" "second" "third" "inner"))
      (should (equal '("good") (jai-ts-mode-inference-test (concat source "s." name ".| }")))))
    (should (equal '("other") (jai-ts-mode-inference-test (concat source "s.tail.| }"))))))

(ert-deftest jai-ts-mode-conditional-alternatives ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"lib.jai\";
main :: (s: S) { s.compare(1); s.value; s.value.|; }")
        ("lib.jai" . "A :: struct { good: int; } B :: struct { other: int; }
S :: struct {
  #if CUSTOM { compare :: custom; value: A; }
  else { compare :: (x: int) -> int { return x; } value: B; }
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "s.compare")
      (should (equal '(("lib.jai" 3 15) ("lib.jai" 4 9)) (jai-ts-mode-test-targets "compare")))
      (search-forward "s.value")
      (should (length= (jai-ts-mode-test-targets "value") 2))
      (should-not (jai-ts-mode-test-candidates))
      (with-current-buffer (find-file-noselect "lib.jai")
        (jai-ts-mode)
        (goto-char 1)
        (dolist (pos '((3 15) (4 9)))
          (search-forward "compare")
          (should (equal (list (cons "lib.jai" pos)) (jai-ts-mode-test-targets "compare")))
          (should (equal '(("app.jai" 2 19)) (jai-ts-mode-test-targets "compare" t))))))))

(ert-deftest jai-ts-mode-conditional-escaped-member ()
  (jai-ts-mode-test-project
      '(("app.jai" . "S :: struct {
  #if COUNT { add\\_collisions: int; }
}
f :: (s: S) { s.add_collisions += 1; }
g :: (s: S) { s.add\\_collisions += 1; }
h :: () { s := S.{add\\_collisions = 1}; }"))
    (let ((jai-ts-mode-reference-scope 'application))
      (goto-char 1) (search-forward "add\\_collisions")
      (should (equal "add_collisions" (xref-backend-identifier-at-point 'jai-ts-mode)))
      (should (equal '(("app.jai" 4 16) ("app.jai" 5 16) ("app.jai" 6 18))
                     (jai-ts-mode-test-targets "add_collisions" t)))
      (dolist (spelling '("s.add_collisions" "s.add\\_collisions" "{add\\_collisions"))
        (search-forward spelling)
        (should (equal '(("app.jai" 2 14)) (jai-ts-mode-test-targets "add_collisions"))))))
  (should (equal '("value")
                 (jai-ts-mode-inference-test
                  "S :: struct { #if F { Foo\\_Bar :: struct { value: int; } } }
f :: (s: S) { s.Foo_Bar.| }"))))

(ert-deftest jai-ts-mode-conditional-promotion ()
  (should (equal '("direct") (jai-ts-mode-inference-test
                             "A :: struct { direct: int; } B :: struct { wrong: int; }
V :: struct { x: B; }
S :: struct { #if FLAG { using v: V; x: A; } }
f :: (s: S) { s.x.| }")))
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct { wrong: int; } B :: struct { other: int; }
V :: struct { x: B; }
S :: struct { #if FLAG { x: A; } else { using v: V; } }
f :: (using s: S) { s.x; x; s.x.| }"))
    (search-forward "s.x")
    (let ((hits (jai-ts-mode-test-targets "x")))
      (should (equal '(3 2) (mapcar #'cadr hits)))
      (search-forward "x")
      (should (equal hits (jai-ts-mode-test-targets "x"))))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-conditional-inner-shadowing ()
  (jai-ts-mode-test-project
      '(("app.jai" . "S :: struct (T: Type) {
  Inner :: struct { #if F { T :: string; }
                    else { T :: bool; }
                    x: T; }
}"))
    (search-forward "x: T")
    (should (equal '(2 3) (mapcar #'cadr (jai-ts-mode-test-targets "T"))))))

(ert-deftest jai-ts-mode-conditional-enum-and-cases ()
  (should (equal '("FIRST" "OTHER" "SECOND")
                 (jai-ts-mode-inference-test
                  "E :: enum { #if FLAG { FIRST; OTHER :: 7; } else SECOND; }
main :: (x: E) { x = .|; }")))
  (should (equal '("a" "b" "c")
                 (jai-ts-mode-inference-test
                  "S :: struct { #if FLAG == { case .A; a: int; case .B; { b: int; } case; c: int; } }
main :: (s: S) { s.| }"))))

(ert-deftest jai-ts-mode-conditional-local-owner ()
  (jai-ts-mode-test-project
      '(("main.jai" . "f :: () {
    S :: struct { #if FLAG { field: int; } else field: bool; }
    s: S;
    s.field;
    #if FLAG { local := 1; print(local); }
}"))
    (search-forward "field")
    (should-not (jai-ts-mode-xref-local-p "field"))
    (should (equal '(("main.jai" 2 29)) (jai-ts-mode-test-targets "field")))
    (search-forward "s.field")
    (should (length= (jai-ts-mode-test-targets "field") 2))
    (search-forward "print(local")
    (should (jai-ts-mode-xref-local-p "local"))))

(ert-deftest jai-ts-mode-conditional-inline-local ()
  "A local declared after #if is visible in later statements of its block."
  (jai-ts-mode-test-project
      '(("main.jai" . "DX12 :: struct { viewport: int; }
run :: () {
    #if OS == .WINDOWS  gpu: DX12;
    while true {
        #if OS == .WINDOWS {
            aspect := gpu.viewport;
        }
    }
}"))
    (search-forward "aspect := gpu")
    (should (equal '(("main.jai" 3 24)) (jai-ts-mode-test-targets "gpu")))
    (search-forward "viewport")
    (should (equal '(("main.jai" 1 17)) (jai-ts-mode-test-targets "viewport")))
    (search-backward "gpu:")
    (should (equal '(("main.jai" 6 22)) (jai-ts-mode-test-targets "gpu" t)))))

(ert-deftest jai-ts-mode-conditional-inline-shadowing ()
  "Keep the outer binding in the initializer, the other arm and after the block."
  (jai-ts-mode-test-project
      '(("main.jai" . "run :: (value: int) {
    {
        #if FLAG value := value; else print(value);
        print(value);
    }
    print(value);
}"))
    (search-forward ":= value")
    (should (equal '(("main.jai" 1 8)) (jai-ts-mode-test-targets "value")))
    (dolist (target '((1 8) (3 17) (1 8)))
      (search-forward "print(value")
      (should (equal (list (cons "main.jai" target)) (jai-ts-mode-test-targets "value"))))))

(ert-deftest jai-ts-mode-conditional-alias-return ()
  (should-not (jai-ts-mode-inference-test
               "V :: struct { wrong: int; }
S :: struct { #if FLAG { make :: other; } else { make :: () -> V {} } }
f :: (s: S) { s.make().| }")))

(provide 'jai-ts-mode-conditional-test)
;;; jai-ts-mode-conditional-test.el ends here
