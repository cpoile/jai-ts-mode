;;; jai-ts-mode-import-branch-test.el --- Conditional import aliases -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-completion)

(ert-deftest jai-ts-mode-import-branch-aliases ()
  "Select only the matching alias, including under a nested else #if."
  (jai-ts-mode-test-project
      '(("main.jai" . "#if A {
M :: #import,file \"a.jai\";
X :: M.Node;
} else #if B {
using,except(Node) M :: #import,file \"b.jai\";
Y :: M.Node;
f :: (v: M.Node) { v.other; }
} else {
M :: #import,file \"c.jai\";
Z :: M.Node;
}")
        ("a.jai" . "Node :: struct { first: int; }")
        ("b.jai" . "Node :: struct { other: int; }")
        ("c.jai" . "Node :: struct { last: int; }"))
    (let ((jai-ts-mode-reference-scope 'application))
      (pcase-dolist (`(,text ,file)
                     '(("X :: M" "a.jai") ("Y :: M" "b.jai")
                       ("v: M" "b.jai") ("Z :: M" "c.jai")))
        (search-forward text)
        (should (equal (jai-ts-mode-test-targets "M") (list (list file 1 0))))
        (when (equal file "b.jai")
          (should (equal (jai-ts-mode-test-targets "M" t)
                         '(("main.jai" 6 5) ("main.jai" 7 9)))))
        (search-forward ".Node")
        (should (equal (jai-ts-mode-test-targets "Node") (list (list file 1 0)))))
      (goto-char 1)
      (search-forward "v.other")
      (should (equal (jai-ts-mode-test-targets "other") '(("b.jai" 1 17)))))))

(ert-deftest jai-ts-mode-import-branch-ambiguous ()
  "Keep aliases from independent conditions or outside the conditional."
  (dolist (source '("#if A { M :: #import \"A\"; } else { M :: #import \"B\"; } X :: M.Node;"
                    "#if A { M :: #import \"A\"; X :: M.Node; } #if B { M :: #import \"B\"; }"
                    "#if A { M :: #import \"A\"; X :: M.Node; } M :: #import \"B\";"))
    (jai-ts-mode-test-project
        `(("main.jai" . ,source)
          ("modules/A.jai" . "Node :: struct {}")
          ("modules/B.jai" . "Node :: struct {}"))
      (search-forward "X :: M")
      (should (length= (jai-ts-mode-test-targets "M") 2))
      (search-forward ".Node")
      (should-not (jai-ts-mode-test-targets "Node")))))

(ert-deftest jai-ts-mode-import-branch-typing ()
  "Track an alias after a procedure while editing the procedure body."
  (jai-ts-mode-test-project
      '(("main.jai" . "#if A { M :: #import \"A\"; f :: () { M.fi; } }
else { M :: #import \"B\"; }")
        ("modules/A.jai" . "first :: 1;")
        ("modules/B.jai" . "final :: 2;"))
    (search-forward "M.fi")
    (dotimes (_ 2)
      (let ((cap (jai-ts-mode-completion-at-point)))
        (should (equal (all-completions "fi" (nth 2 cap)) '("first"))))
      (save-excursion (backward-char 4) (insert (make-string 64 ?\s))))))

(ert-deftest jai-ts-mode-import-branch-incomplete ()
  "Support the dot being typed, but reject damaged branch syntax."
  (pcase-dolist (`(,body ,want)
                 '(("M.|" ("first")) ("v: M.|;" ("first"))
                   ("M.|; broken :::;" nil)))
    (jai-ts-mode-test-project
        `(("main.jai" . ,(format "#if A { f :: () { %s } M :: #import \"A\"; }
else { M :: #import \"B\"; }" body))
          ("modules/A.jai" . "first :: 1;")
          ("modules/B.jai" . "final :: 2;"))
      (should (equal (jai-ts-mode-test-candidates) want)))))

(ert-deftest jai-ts-mode-import-branch-opposite-only ()
  "Never resolve a single alias proven unavailable in this branch."
  (jai-ts-mode-test-project
      '(("main.jai" . "#if A { M :: #import \"A\"; } else { X :: M.Node; }")
        ("modules/A.jai" . "Node :: struct {}"))
    (search-forward "X :: M.Node")
    (should-not (jai-ts-mode-test-targets "Node"))))

(provide 'jai-ts-mode-import-branch-test)
;;; jai-ts-mode-import-branch-test.el ends here
