;;; jai-ts-mode-callback-test.el --- Calls through procedure types -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-eldoc-test)
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-callback-parameter ()
  "A callback shadows a global procedure and exposes its own named arguments."
  (jai-ts-mode-test-project
      '(("app.jai" . "call :: (wrong: string) {}
apply :: (call: (x: int) -> bool) {
    call(x = 1);
}"))
    (search-forward "    call")
    (should (equal '(("app.jai" 2 10)) (jai-ts-mode-test-targets "call")))
    (should (string-prefix-p "call: (x: int) -> bool" (jai-ts-mode-doc-at-point)))
    (search-forward "(x")
    (should (equal '(("app.jai" 2 17)) (jai-ts-mode-test-targets "x")))
    (let (text)
      (jai-ts-mode-eldoc (lambda (s) (setq text s)))
      (should (equal text "call: (x: int) -> bool"))
      (should (eq (get-text-property (string-search "x:" text) 'face text)
                  'eldoc-highlight-function-argument)))))

(ert-deftest jai-ts-mode-callback-member ()
  "Read a foreign callback's complete signature and argument positions."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\"; main :: (s: S) { s.cb(1, flag = true); s.done(); }")
        ("modules/Lib.jai" . "S :: struct {
    // Dispatch.
    cb: #type (x: int,
               flag: bool) -> (n: int, ok: bool) #c_call;
    done: ();
}"))
    (search-forward "s.cb")
    (should (equal '(("Lib.jai" 3 4)) (jai-ts-mode-test-targets "cb")))
    (let ((signature "cb: (x: int, flag: bool) -> (n: int, ok: bool)\n\nDispatch.") text)
      (should (string-prefix-p signature (jai-ts-mode-doc-at-point)))
      (search-forward "flag")
      (should (equal '(("Lib.jai" 4 15)) (jai-ts-mode-test-targets "flag")))
      (jai-ts-mode-eldoc (lambda (s) (setq text s)))
      (should (equal text signature))
      (should (eq (get-text-property (string-search "flag:" text) 'face text)
                  'eldoc-highlight-function-argument))
      (search-forward "s.done(")
      (jai-ts-mode-eldoc (lambda (s) (setq text s)))
      (should (equal text "done: ()"))
      (should-not (get-file-buffer (expand-file-name "modules/Lib.jai"))))))

(ert-deftest jai-ts-mode-callback-only-direct-types ()
  (dolist (type '("int" "(int)" "[] (x: int) -> bool" "*(x: int) -> bool"))
    (should-not (jai-ts-mode-test-eldoc
                 (concat "f :: (wrong: string) {} main :: (f: " type ") { f(|1); }")))))

(ert-deftest jai-ts-mode-callback-argument-order ()
  "Named arguments reset the positional slot.  Context overrides have none."
  (let ((start "f :: (a: int, b: int, c: int) {} main :: () { f("))
    (dolist (end '("b=2, |3);" "b=2, |3); }" "b=2, |"))
      (let ((text (jai-ts-mode-test-eldoc (concat start end))))
        (should (eq (get-text-property (string-search "c:" text) 'face text)
                    'eldoc-highlight-function-argument))))
    (dolist (end '("1,, a=|2); }" "1,, |"))
      (let ((text (jai-ts-mode-test-eldoc (concat start end))))
        (should text)
        (should-not (text-property-any 0 (length text) 'face
                                       'eldoc-highlight-function-argument text))))))

(provide 'jai-ts-mode-callback-test)
;;; jai-ts-mode-callback-test.el ends here
