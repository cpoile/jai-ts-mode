;;; jai-ts-mode-module-parameters-test.el --- Module visibility -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-xref)

(ert-deftest jai-ts-mode-index-module-parameters ()
  "Both parameter lists are visible through loads, but hidden from imports."
  (dolist (jai-ts-mode-index-fast-scan '(nil t))
    (jai-ts-mode-test-project
        '(("modules/Draw/helper.jai" . "show :: () { if VERBOSE { render(LIMIT); } }")
          ("modules/Draw/module.jai" . "#load \"helper.jai\";
#module_parameters(VERBOSE := false)(LIMIT: int = 3);
#import \"Defaults\";")
          ("modules/Defaults.jai" . "#scope_file VERBOSE :: 1;")
          ("app.jai" . "#import \"Draw\"; Draw :: #import \"Draw\";"))
      (let* ((file (expand-file-name "modules/Draw/module.jai" root))
             (inside (jai-ts-mode-index-view))
             (limit (car (jai-ts-mode-index-get "LIMIT" inside))))
        (should (eq (jai-ts-mode-entry-scope limit) 'module))
        (should (eq (jai-ts-mode-entry-line limit) :unknown))
        (should (equal (jai-ts-mode-entry-type (jai-ts-mode-index-hydrate limit)) "int"))
        (goto-char 1)
        (search-forward "VERBOSE")
        (should (equal (mapcar #'xref-item-location
                               (xref-backend-definitions 'jai-ts-mode "VERBOSE"))
                       (list (xref-make-file-location file 2 19))))
        (should-not (get-file-buffer file)))
      (with-current-buffer (find-file-noselect (expand-file-name "app.jai" root))
        (jai-ts-mode)
        (dolist (ns '(nil "Draw"))
          (let ((view (jai-ts-mode-index-view ns)))
            (should (jai-ts-mode-index-get "show" view))
            (should-not (jai-ts-mode-index-get "VERBOSE" view))
            (should-not (jai-ts-mode-index-get "LIMIT" view))))))))

(ert-deftest jai-ts-mode-index-module-parameter-lists ()
  "Keep module parameters distinct from callback parameters and following declarations."
  (with-temp-buffer
    (insert "#scope_file\n#module_parameters (run: #type (path: string) = null) (limit: int);
private :: 1;")
    (let* ((parser (treesit-parser-create 'jai))
           (entries (jai-ts-mode-index--scan "test.jai" parser)))
      (should (equal (mapcar #'jai-ts-mode-entry-name entries) '("run" "limit" "private")))
      (should (equal (mapcar #'jai-ts-mode-entry-scope entries) '(module module file)))
      (should (eq :fallback (jai-ts-mode-index--fast-scan "test.jai")))))
  (dolist (source '("#module_parameters(FLAG := true, debug: bool)(size: int = 256);"
                    "#module_parameters()(FLAG := true, debug: bool, size: int = 256);"
                    "#program_parameters(FLAG := true, debug: bool, size: int = 256);"))
    (with-temp-buffer
      (insert source)
      (let ((fast (jai-ts-mode-index--fast-scan "test.jai")))
        (should (equal fast (jai-ts-mode-index--scan "test.jai" (treesit-parser-create 'jai) t)))
        (should (equal (mapcar #'jai-ts-mode-entry-name fast) '("FLAG" "debug" "size")))))))

(provide 'jai-ts-mode-module-parameters-test)
;;; jai-ts-mode-module-parameters-test.el ends here
