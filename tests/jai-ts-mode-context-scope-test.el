;;; jai-ts-mode-context-scope-test.el --- Context field visibility -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-context-scope-references ()
  "Keep qualified and unqualified uses separate, even with identical names."
  (jai-ts-mode-test-project
      '(("app.jai" . "#add_context extra: int;
extra :: 2;
main :: () { context.extra; x := extra; }"))
    (let ((jai-ts-mode-reference-scope 'application))
      (dolist (expect '((1 13 21) (2 0 33)))
        (pcase-let ((`(,line ,column ,use) expect))
          (goto-char (point-min))
          (forward-line (1- line))
          (search-forward "extra")
          (should (equal (jai-ts-mode-test-targets "extra" t)
                         (list (list "app.jai" 3 use))))
          (goto-char (point-min))
          (forward-line 2)
          (forward-char (1+ use))
          (should (equal (jai-ts-mode-test-targets "extra")
                         (list (list "app.jai" line column)))))))))

(ert-deftest jai-ts-mode-context-scope-visibility ()
  "The context receiver owns its fields.  Imports cannot export them as globals."
  (dolist (jai-ts-mode-index-fast-scan '(nil t))
    (jai-ts-mode-test-project
        '(("app.jai" . "#import \"Lib\";
#add_context first, second: int;
#add_context flag :: true;
main :: () { context.first; context.second; context.flag; }")
          ("modules/Lib.jai" . "#add_context hidden: int;
available :: 42;"))
      (let ((view (jai-ts-mode-index-view)))
        (should (jai-ts-mode-index-get "available" view))
        (dolist (name '("hidden" "first" "second" "flag"))
          (should-not (jai-ts-mode-index-get name view))))
      (dolist (name '("first" "second" "flag"))
        (search-forward (concat "context." name))
        (should (length= (jai-ts-mode-test-targets name) 1))))))

(ert-deftest jai-ts-mode-context-scope-disk ()
  "Exclude context declarations without suppressing neighboring or quoted names."
  (let ((text "before :: 1;
#add_context /* a field */ first, second: int;
#add_context flag :: true;
#add_context #as using base: State;
#if DEBUG { #add_context debug := false; }
quoted :: #code #add_context value: int;
after :: 2;"))
    (jai-ts-mode-test-project
        `(("app.jai" . "") ("disk.jai" . ,text))
      (let* ((file (expand-file-name "disk.jai" root))
             (light
              (with-temp-buffer
                (insert text)
                (let ((parser (treesit-parser-create 'jai)))
                  (should-not (treesit-node-check (treesit-parser-root-node parser) 'has-error))
                  (should (equal (mapcar #'jai-ts-mode-entry-name
                                         (jai-ts-mode-index--scan file parser))
                                 '("before" "quoted" "after")))
                  (jai-ts-mode-index--scan file parser t)))))
        (dolist (jai-ts-mode-index-fast-scan '(nil t))
          (should (equal light (jai-ts-mode-index--scan-disk file))))))))

(provide 'jai-ts-mode-context-scope-test)
;;; jai-ts-mode-context-scope-test.el ends here
