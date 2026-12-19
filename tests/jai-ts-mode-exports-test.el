;;; jai-ts-mode-exports-test.el --- Re-export visibility and cost -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)

(ert-deftest jai-ts-mode-index-filtered-reexports ()
  (dolist (scope '("file" "module"))
    (dolist (filter '("only(Exposed)" "only .[\"Exposed\"]" "except .[\"Extra\"]"))
      (jai-ts-mode-test-project
          `(("app.jai" . "#import \"Wrapper\";")
            ("modules/Wrapper.jai" .
             ,(format "#scope_%s Lib :: #import \"Lib\"; #scope_export using,%s Lib;"
                      scope filter))
            ("modules/Lib.jai" . "Exposed :: 1; Extra :: 2;"))
        (let ((names (jai-ts-mode-index-names (jai-ts-mode-index-view))))
          (should (member "Exposed" names))
          (should-not (member "Extra" names))
          (should-not (member "Lib" names)))))))

(ert-deftest jai-ts-mode-index-hidden-alias-other-file ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Wrapper\";")
        ("modules/Wrapper.jai" . "#load \"other.jai\"; using Lib;")
        ("modules/other.jai" . "#scope_file Lib :: #import \"Lib\";")
        ("modules/Lib.jai" . "Hidden :: 1;"))
    (should-not (gethash "Hidden" (jai-ts-mode-index-visible)))))

(ert-deftest jai-ts-mode-index-empty-export-diamonds ()
  (dolist (leaf '("#scope_module hidden :: 1;" "#import \"Root\";"))
    (let* ((depth 7)
           (imports (lambda (i) (format "#import \"X%d\"; #import \"Y%d\";" i i)))
           (files (cl-loop for i from 1 to depth append
                           (cl-loop for name in '("X" "Y")
                                    collect (cons (format "modules/%s%d.jai" name i)
                                                  (if (= i depth) leaf (funcall imports (1+ i)))))))
           (reads 0) (orig (symbol-function 'jai-ts-mode-index--read-exports)))
      (jai-ts-mode-test-project
          (append `(("app.jai" . "#import \"Root\";") ("modules/Root.jai" . ,(funcall imports 1))) files)
        (cl-letf (((symbol-function 'jai-ts-mode-index--read-exports)
                   (lambda (&rest args) (cl-incf reads) (apply orig args))))
          (should-not (gethash "hidden" (jai-ts-mode-index-visible)))
          (should (= reads (1+ (* depth 2)))))))))

(ert-deftest jai-ts-mode-index-cyclic-import-filters ()
  (dolist (source '("#import \"B\"; using,only(y) A :: #import \"A\";"
                    "using,only(y) A :: #import \"A\"; #import \"B\";"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,source)
          ("modules/A.jai" . "x :: 1; y :: 2; #import \"B\";")
          ("modules/B.jai" . "#import \"A\";"))
      (let ((table (jai-ts-mode-index-visible)))
        (should (length= (gethash "x" table) 1))
        (should (length= (gethash "y" table) 1))))))

(ert-deftest jai-ts-mode-index-sibling-public-using ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"sibling.jai\";")
        ("sibling.jai" . "#scope_file Lib :: #import \"Lib\"; #scope_export using,only(x) Lib;")
        ("modules/Lib.jai" . "x :: 1; y :: 2;"))
    (let ((table (jai-ts-mode-index-visible)))
      (should (gethash "x" table))
      (should-not (gethash "y" table))
      (should-not (gethash "Lib" table)))))

(provide 'jai-ts-mode-exports-test)
;;; jai-ts-mode-exports-test.el ends here
