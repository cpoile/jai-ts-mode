;;; jai-ts-mode-case-scope-test.el --- Local case scopes -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-case-scope-shadowing ()
  "Case labels and variable initializers retain the enclosing binding."
  (jai-ts-mode-test-project
      '(("main.jai" . "run :: (tag: int) {
    value := 10;
    if tag == {
      case 1;
        va\\  lue := value;
        print(value);
      case value;
        print(value);
        value :: 2;
      case;
        value:, tag = pair();
        print(value);
    }
    print(value);
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "value :=") (backward-char 3)
      (should (equal (jai-ts-mode-test-targets "value" t)
                     '(("main.jai" 5 20) ("main.jai" 7 11) ("main.jai" 14 10))))
      (search-forward "print(value")
      (should (equal (jai-ts-mode-test-targets "value") '(("main.jai" 5 8))))
      (should (= (xref-match-length (car (xref-backend-definitions 'jai-ts-mode "value"))) 8))
      (should (equal (jai-ts-mode-test-targets "value" t) '(("main.jai" 6 14))))
      (search-forward "print(value")
      (should (equal (jai-ts-mode-test-targets "value") '(("main.jai" 9 8))))
      (search-forward "print(value")
      (should (equal (jai-ts-mode-test-targets "value") '(("main.jai" 11 8)))))))

(ert-deftest jai-ts-mode-case-scope-using ()
  "Each case can promote a different receiver without leaking its fields."
  (jai-ts-mode-test-project
      '(("main.jai" . "A :: struct { field: int; }
B :: struct { field: string; }
field :: true;
run :: (tag: int, ptr: *void) {
    if tag == {
      case 1;
        using c := cast(*A) ptr;
        print(field);
      case 2;
        using c := cast(*B) ptr;
        print(field);
      case;
        print(field);
    }
}"))
    (dolist (target '(("main.jai" 1 14) ("main.jai" 2 14) ("main.jai" 3 0)))
      (search-forward "print(field")
      (should (equal (jai-ts-mode-test-targets "field") (list target))))))

(ert-deftest jai-ts-mode-case-scope-import-and-procedure ()
  "The branch owns standalone imports and local procedure overloads."
  (jai-ts-mode-test-project
      '(("main.jai" . "go :: () {}
run :: (tag: int) {
    if tag == {
      case pick;
        #import \"One\";
        go :: () { pick(); }
        go();
      case;
        go(); pick();
    }
}")
        ("modules/One.jai" . "pick :: () {}"))
    (search-forward "case pick")
    (should-not (jai-ts-mode-test-targets "pick"))
    (search-forward "pick")
    (should (equal (jai-ts-mode-test-targets "pick") '(("One.jai" 1 0))))
    (search-forward "go()") (backward-char 2)
    (should (equal (jai-ts-mode-test-targets "go") '(("main.jai" 6 8))))
    (search-forward "go()") (backward-char 2)
    (should (equal (jai-ts-mode-test-targets "go") '(("main.jai" 1 0))))
    (search-forward "pick")
    (should-not (jai-ts-mode-test-targets "pick"))))

(provide 'jai-ts-mode-case-scope-test)
;;; jai-ts-mode-case-scope-test.el ends here
