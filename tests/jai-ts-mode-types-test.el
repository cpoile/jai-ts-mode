;;; jai-ts-mode-types-test.el --- Concrete members -*- lexical-binding: t; -*-
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-types-receivers ()
  (dolist (expr '("v." "v.x" "p.pos." "p.pos.x" "(v)." "P.{}.pos." "make().pos."
                  "ptr." "items[0]." "literal." "copy." "converted." "made.pos."))
    (with-temp-buffer
      (insert "V :: struct { x, y: float; } P :: struct { pos: V; }
make :: () -> P { return .{}; }
main :: (v: V, p: P, ptr: *V, items: []V) {
literal := V.{}; copy := literal; converted := cast(*V) ptr; made := make(); "
              expr "| }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (expr) (should (member "x" (jai-ts-mode-test-candidates)))))))

(ert-deftest jai-ts-mode-types-imports ()
  (dolist (expr '("M.make().pos." "p.pos." "v." "M.V.{}." "M.V."))
    (jai-ts-mode-test-project
        `(("main.jai" . ,(concat "M :: #import \"Lib\"; V :: struct { wrong: int; }
main :: (p: M.P, v: M.V) { " expr "| }"))
          ("modules/Lib.jai" . "V :: struct { x: int; } P :: struct { pos: V; } make :: () -> P {}"))
      (ert-info (expr) (should (equal '("x") (jai-ts-mode-test-candidates)))))))

(ert-deftest jai-ts-mode-types-enum ()
  (with-temp-buffer
    (insert "Color :: enum { Red; Green :: 2; } main :: () { Color.| }")
    (delay-mode-hooks (jai-ts-mode))
    (should (equal (sort (jai-ts-mode-test-candidates) #'string<) '("Green" "Red")))))

(ert-deftest jai-ts-mode-types-ambiguous ()
  (dolist (expr '("make()." "items." "missing.V." "unknown."))
    (with-temp-buffer
      (insert "V :: struct { x: int; } make :: () -> V {} make :: (x: int) -> int {}
main :: (items: []V) { " expr "| }")
      (delay-mode-hooks (jai-ts-mode))
      (should-not (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-types-navigation-and-eldoc ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; main :: (v: M.V) { v.run(1); }")
        ("modules/Lib.jai" . "V :: struct {\n    run :: (n: int) {}\n}"))
    (goto-char 1) (search-forward "run")
    (let* ((items (xref-backend-definitions 'jai-ts-mode "run"))
           (loc (xref-item-location (car items))) doc)
      (should (= (xref-file-location-line loc) 2))
      (should (= (xref-file-location-column loc) 4))
      (forward-char)
      (jai-ts-mode-eldoc (lambda (s) (setq doc s)))
      (should (equal doc "run :: (n: int)")))))

(ert-deftest jai-ts-mode-types-origin ()
  (dolist (expr '("M.make()." "M.obj." "M.Sub.T." "create()."))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "M :: #import \"Lib\"; #import \"Open\"; Sub :: #import \"Other\";
T :: struct { wrong: int; } main :: () { " expr "| }"))
          ("modules/Lib.jai" . "Sub :: #import \"Nested\"; make :: () -> Sub.T {} obj: Sub.T;")
          ("modules/Nested.jai" . "T :: struct { first: int; }")
          ("modules/Open.jai" . "T :: struct { first: int; } create :: () -> T {}")
          ("modules/Other.jai" . "T :: struct { wrong: int; }"))
      (ert-info (expr) (should (equal '("first") (jai-ts-mode-test-candidates)))))))

(ert-deftest jai-ts-mode-types-lexical-initializer ()
  (dolist (expr '("copy." "b.a."))
    (with-temp-buffer
      (insert "A :: struct { first: int; } B :: struct { using a: A; }
main :: (a: A, b: B) { copy := a; { a: B; " expr "| } }")
      (delay-mode-hooks (jai-ts-mode))
      (should (equal '("first") (jai-ts-mode-test-candidates)))))
  (with-temp-buffer
    (insert "A :: struct { x: int; } B :: struct { y: int; }
main :: () { foo :: () -> A {} foo :: (x:int) -> B {} foo().| }")
    (delay-mode-hooks (jai-ts-mode))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-types-loaded-factory ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"factory.jai\"; T :: struct { first: int; } main :: () { make().| }")
        ("factory.jai" . "make :: () -> T {}"))
    (should (equal '("first") (jai-ts-mode-test-candidates))))
  (dolist (expr '("make()." "M.make()."))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "using M :: #import \"Lib\"; main :: () { " expr "| }"))
          ("modules/Lib.jai" . "#load \"factory.jai\"; #scope_module T :: struct { first: int; }")
          ("modules/factory.jai" . "make :: () -> T {}"))
      (should (equal '("first") (jai-ts-mode-test-candidates)))
      (should-not (gethash "T" (jai-ts-mode-index-visible "M"))))))

(ert-deftest jai-ts-mode-types-private-and-overloaded-factories ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"factory.jai\"; #scope_file T :: struct { wrong: int; } main :: () { make().| }")
        ("factory.jai" . "T :: struct { first: int; } make :: () -> T {}"))
    (should (equal '("first") (jai-ts-mode-test-candidates))))
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; main :: () { M.make().| }")
        ("modules/Lib.jai" . "#load \"factory.jai\"; T :: struct { first: int; } make :: () -> T {}")
        ("modules/factory.jai" . "make :: (x: int) -> T {}"))
    (should (equal '("first") (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-types-preload-in-sibling ()
  (dolist (source '("make :: () -> *Type_Info {}"
                    "Type_Info :: struct { own: int; } make :: () -> *Type_Info {}"))
    (jai-ts-mode-test-project
        `(("app.jai" . "#load \"factory.jai\"; main :: () { make().| }")
          ("factory.jai" . ,source)
          ("sdk/modules/Preload.jai" . "Type_Info :: struct { size: int; }"))
      (should (equal (if (string-prefix-p "make" source) '("size") '("own"))
                     (jai-ts-mode-test-candidates))))))

(provide 'jai-ts-mode-types-test)
