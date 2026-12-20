;;; jai-ts-mode-literal-layout-test.el --- Any and array layouts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-builtin-test)
(require 'jai-ts-mode-compiler-values-test)

(defconst jai-ts-mode-literal-layout--sdk
  (cons "sdk/modules/Preload.jai"
        (concat "Any_Struct :: struct { type: *Type_Info; value_pointer: *void; }
Type_Info :: struct { runtime_size: int; }
" jai-ts-mode-builtin-preload)))

(ert-deftest jai-ts-mode-literal-layout-any ()
  (dolist (expr '("x" "p" "v[0]" "v.data[0]" "it" "x.type" "v"))
    (ert-info (expr)
      (jai-ts-mode-test-project
          `(("app.jai" . ,(concat "Any_Struct :: struct { wrong: int; }
Type_Info :: struct { wrong: int; }
f :: (x: Any, p: *Any, v: .. Any) { for v { " expr ".| } }"))
            ,jai-ts-mode-literal-layout--sdk)
        (should (equal (sort (jai-ts-mode-test-candidates) #'string<)
                       (pcase expr
                         ("v" '("count" "data"))
                         ("x.type" '("runtime_size"))
                         (_ '("type" "value_pointer")))))))))

(ert-deftest jai-ts-mode-literal-layout-shadowing ()
  (dolist (code '("Any :: struct { own: int; } f :: (x: Any) { x.| }"
                  "f :: () { Any :: struct { own: int; } x: Any; x.| }"
                  "Box :: struct (Any: Type) { v: Any; }
Item :: struct { own: int; } f :: (x: Box(Item)) { x.v.| }"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,code) ,jai-ts-mode-literal-layout--sdk)
      (should (equal (jai-ts-mode-test-candidates) '("own")))))
  (dolist (code '("Any :: Missing; f :: (x: Any) { x.| }"
                  "Any :: A; Any :: B; f :: (x: Any) { x.| }"
                  "f :: (Any: Type, x: Any) { x.| }"
                  "X :: struct { Any :: Missing; } f :: (using p: X) { x: Any; x.| }"
                  "f :: (x: Any) { x[0].| }"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,code) ,jai-ts-mode-literal-layout--sdk)
      (should-not (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-literal-layout-ambiguous-promotions ()
  (dolist (name '("OS" "CPU" "context"))
    (jai-ts-mode-test-project
        (cons (cons "app.jai" (concat "A :: struct { OS: int; CPU: int; context: int; }
B :: struct { OS: int; CPU: int; context: int; }
f :: (using a: A, using b: B) { " name ".| }"))
              jai-ts-mode-compiler-values--sdk)
      (should-not (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-literal-layout-arrays ()
  (dolist (expr '("local" "global" "constant" "M.Item.[]"
                  "M.Item.[.{}][0]" "constant.data[0]" "global[0]" "local[0]"))
    (ert-info (expr)
      (jai-ts-mode-test-project
          `(("app.jai" . ,(concat "M :: #import \"Lib\";
Item :: struct { wrong: int; }
constant :: M.Item.[.{}];
global := M.Item.[.{}];
f :: () { local := M.Item.[.{}]; " expr ".| }"))
            ("modules/Lib.jai" . "Item :: struct { good: int; }")
            ,jai-ts-mode-literal-layout--sdk)
        (should (equal (sort (jai-ts-mode-test-candidates) #'string<)
                       (if (string-suffix-p "[0]" expr) '("good") '("count" "data"))))))))

(ert-deftest jai-ts-mode-literal-layout-no-guess ()
  (dolist (expr '(".[]" "implicit" "malformed" "items[0][1]" "items.allocated"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "implicit :: .[1, 2]; malformed := string.[,];
f :: () { items := string.[]; " expr ".| }"))
          ,jai-ts-mode-literal-layout--sdk)
      (should-not (jai-ts-mode-test-candidates))))
  (jai-ts-mode-test-project
      '(("app.jai" . "Any_Struct :: struct { wrong: int; } f :: (x: Any) { x.| }"))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-literal-layout-jumps ()
  (jai-ts-mode-test-project
      `(("app.jai" . "values :: string.[]; f :: (x: Any) { x.value_pointer; values.count; }")
        ,jai-ts-mode-literal-layout--sdk)
    (search-forward ".value_pointer")
    (should (equal (jai-ts-mode-test-targets "value_pointer") '(("Preload.jai" 1 41))))
    (search-forward ".count")
    (should (equal (jai-ts-mode-test-targets "count") '(("Preload.jai" 4 26))))))

(provide 'jai-ts-mode-literal-layout-test)
;;; jai-ts-mode-literal-layout-test.el ends here
