;;; jai-ts-mode-eldoc-test.el --- Eldoc checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'jai-ts-mode)
(require 'jai-ts-mode-index-test)

(defun jai-ts-mode-test-eldoc (source)
  (with-temp-buffer
    (insert source)
    (search-backward "|")
    (delete-char 1)
    (delay-mode-hooks (jai-ts-mode))
    (let ((before (point)) result)
      (jai-ts-mode-eldoc (lambda (text &rest _) (setq result text)))
      (should (= (point) before))
      result)))

(ert-deftest jai-ts-mode-eldoc-nested-and-named ()
  (dolist (call '("g(1,2), |3" "\"a,b\", |3" ".{a=1,b=2}, |" "b = |1" "/* a */ b = |1" "#string END\na,b,c\nEND\n, |2"))
    (let ((text (jai-ts-mode-test-eldoc
                 (concat "// Add values.\nf :: (a: int, b := 2) -> int { return a; }\n"
                         "main :: () { f(" call "); }"))))
      (should (equal text "f :: (a: int, b := 2) -> int\n\nAdd values."))
      (should (eq (get-text-property (string-match "b :=" text) 'face text)
                  'eldoc-highlight-function-argument)))))

(ert-deftest jai-ts-mode-eldoc-variadic-incomplete ()
  (let ((text (jai-ts-mode-test-eldoc
               "f :: (a: int, xs: .. Any, flag := false) {} main :: () { f(1, 2, |")))
    (should (eq (get-text-property (string-match "xs:" text) 'face text)
                'eldoc-highlight-function-argument))))

(ert-deftest jai-ts-mode-eldoc-overloads-and-comments ()
  (let ((text (jai-ts-mode-test-eldoc "f :: () {} f :: (n: int) {} main :: () { f(|); }")))
    (should (string-match-p "f :: ()" text))
    (should (string-match-p "f :: (n: int)" text)))
  (should-not (jai-ts-mode-test-eldoc "f :: () {} main :: () { // f(|\n}")))

(ert-deftest jai-ts-mode-eldoc-imported ()
  (jai-ts-mode-test-project
      '(("main.jai" . "M :: #import \"Lib\"; main :: () { M.run(123); }")
        ("modules/Lib.jai" . "run :: (n: int) {}"))
    (goto-char 1) (search-forward "123")
    (let (text)
      (jai-ts-mode-eldoc (lambda (s) (setq text s)))
      (should (equal text "run :: (n: int)")))))

(ert-deftest jai-ts-mode-eldoc-local-overloads ()
  (dolist (ending '("); }" ""))
    (let ((text (jai-ts-mode-test-eldoc
                 (concat "f :: (wrong: int) {} main :: () { f :: (x: int) {} f :: (y: float) {} f(|" ending))))
      (should (string-match-p "x: int" text))
      (should (string-match-p "y: float" text))
      (should-not (string-match-p "wrong" text)))))

(ert-deftest jai-ts-mode-eldoc-narrow ()
  (let ((src "f :: (b: bool) {} f :: (s: string) {} main :: (flag: bool) { f("))
    (dolist (argument '("flag" "true" "b = false"))
      (should (equal (jai-ts-mode-test-eldoc (concat src argument "|); }")) "f :: (b: bool)")))
    (should (string-match-p "\n" (jai-ts-mode-test-eldoc (concat src "unknown|); }"))))))

(provide 'jai-ts-mode-eldoc-test)
