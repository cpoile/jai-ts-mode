;;; jai-ts-mode-inference-test.el --- Inference regressions -*- lexical-binding: t; -*-
(require 'jai-ts-mode-completion-test)

(defun jai-ts-mode-inference-test (source)
  (with-temp-buffer
    (insert source)
    (delay-mode-hooks (jai-ts-mode))
    (sort (jai-ts-mode-test-candidates) #'string<)))

(ert-deftest jai-ts-mode-inference-promotion ()
  (should (equal (jai-ts-mode-inference-test
                  "V :: struct { x,y: int; } A :: V; B :: struct { using,only(x) a: *A; }
C :: struct { using b: B; } main :: (c: C) { c.| }") '("a" "b" "x")))
  (should (equal (jai-ts-mode-inference-test
                  "V :: struct { using next: *V; x: int; } main :: (v: V) { v.| }") '("next" "x")))
  (should-not (jai-ts-mode-inference-test "A :: B; B :: A; main :: (a: A) { a.| }")))

(ert-deftest jai-ts-mode-inference-alias-namespace ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; Alias :: M.T; S :: struct { using a: Alias; }
main :: (s: S) { copy := s; copy.inner.| }")
        ("modules/Lib.jai" . "T :: struct { inner: I; } I :: struct { found: int; }"))
    (should (equal '("found") (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-inference-direct-precedence ()
  (jai-ts-mode-test-project
      '(("app.jai" . "V :: struct { x: int; }\nS :: struct { using v: V; x: bool; }\nmain :: (s: S) { s.x; }"))
    (goto-char (point-max)) (search-backward "x;")
    (let ((items (xref-backend-definitions 'jai-ts-mode "x")))
      (should (length= items 1))
      (should (= 2 (xref-file-location-line (xref-item-location (car items))))))))

(ert-deftest jai-ts-mode-inference-multiple ()
  (dolist (result '("V, W" "(a: V, b: W)"))
    (dolist (name '("a" "b"))
      (should (equal (jai-ts-mode-inference-test
                      (concat "V :: struct { x: int; } W :: struct { y: int; }
pair :: () -> " result " {} main :: () { a,b := pair(); " name ".| }"))
                     (if (equal name "a") '("x") '("y")))))))

(ert-deftest jai-ts-mode-inference-loops ()
  (dolist (expr '("for values { it.| }" "for v: values { v.| }"
                  "for *v, index: values { v.| }" "for *v: values { v[0].| }"
                  "for * values { it[0].| }" "for values { for other: values { it.| } }"))
    (should (equal '("x") (jai-ts-mode-inference-test
                           (concat "V :: struct { x: int; } main :: (values: []V) { " expr " }")))))
  (should-not (jai-ts-mode-inference-test
               "V :: struct { x: int; } main :: (values: []V) { for v,i: values { i.| } }")))

(ert-deftest jai-ts-mode-inference-alias-context ()
  (dolist (expr '("a." "ptr[0]."))
    (should (equal '("x") (jai-ts-mode-inference-test
                           (concat "V :: struct { x: int; } A :: V; P :: *V;
main :: (a: A, ptr: P) { V :: struct { wrong: int; } " expr "| }")))))
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; main :: (s: M.S) { s.inner.| }")
        ("modules/Lib.jai" . "N :: #import \"Other\"; S :: struct { using v: V; }
V :: struct { using t: N.T; } I :: struct { wrong: int; }")
        ("modules/Other.jai" . "T :: struct { inner: I; } I :: struct { right: int; }"))
    (should (equal '("right") (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-inference-repeated-promotions ()
  (let ((source "T0 :: struct { x,y: int; }\n") (count 0)
        (expand (symbol-function 'jai-ts-mode-types--expand)))
    (dotimes (i 16)
      (setq source (concat source (format "T%d :: struct { using,only(x) a: T%d; using,only(y) b: T%d; }\n"
                                          (1+ i) i i))))
    (cl-letf (((symbol-function 'jai-ts-mode-types--expand)
               (lambda (&rest args) (cl-incf count) (apply expand args))))
      (should (equal '("a" "b" "x" "y") (jai-ts-mode-inference-test
                                         (concat source "main :: (t: T16) { t.| }"))))
      (should (<= count 17)))))

(ert-deftest jai-ts-mode-inference-call ()
  (dolist (expr '("id(v)." "id(V.{})." "id(x = v)." "first(vs)." "id(id(v))."
                  "choose(true)." "choose(flag)." "choose(b = false)."))
    (ert-info (expr)
      (should (equal '("x") (jai-ts-mode-inference-test
                            (concat "V :: struct { x: int; } W :: struct { wrong: int; }
id :: (x: $T) -> T {} first :: (s: []$T) -> T {}
choose :: (b: bool) -> V {} choose :: (s: string) -> W {}
main :: (v: V, vs: []V, flag: bool) { " expr "| }")))))))

(ert-deftest jai-ts-mode-inference-initializer-slots ()
  (dolist (expr '("(pair())" "V.{}, W.{}"))
    (should (equal '("y") (jai-ts-mode-inference-test
                          (concat "V :: struct { x: int; } W :: struct { y: int; }
pair :: () -> V,W {} main :: () { a,b := " expr "; b.| }"))))))

(ert-deftest jai-ts-mode-inference-depth ()
  (let ((source "T0 :: struct { x: int; }\n"))
    (dotimes (i 23) (setq source (concat source (format "T%d :: T%d;\n" (1+ i) i))))
    (should (member "x" (jai-ts-mode-inference-test
                         (concat source "S :: struct { using a: T23; using b: T0; }
main :: (v: S) { v.| }"))))))

(ert-deftest jai-ts-mode-generic-pointer-indices ()
  (dolist (expr '("ptr(v)[0]." "get(ps)[0]."))
    (should (equal '("x") (jai-ts-mode-inference-test
                            (concat "V :: struct { x: int; } ptr :: (v: $T) -> *T {}
get :: (p: *$T) -> T {} main :: (v: V, ps: *[]V) { " expr "| }")))))
  (should-not (jai-ts-mode-inference-test
               "V :: struct { x: int; } get :: (p: *$T) -> T {} main :: (p: *V) { get(p)[0].| }")))

(ert-deftest jai-ts-mode-generic-overload-budget ()
  (let ((expr "v") (calls 0) (fn (symbol-function 'jai-ts-mode-call-generic)))
    (dotimes (_ 10) (setq expr (concat "f(" expr ", unknown)")))
    (cl-letf (((symbol-function 'jai-ts-mode-call-generic)
               (lambda (&rest args) (cl-incf calls) (apply fn args))))
      (should (equal '("x") (jai-ts-mode-inference-test
                            (concat "V :: struct { x: int; } f :: (v: $T, a: bool) -> T {}
f :: (v: $T, a: string) -> T {} main :: (v: V) { " expr ".| }"))))
      (should (<= calls 20))))
  (should (jai-ts-mode-call--compatible "Int" "bool")))

(provide 'jai-ts-mode-inference-test)
