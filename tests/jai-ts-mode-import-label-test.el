;;; jai-ts-mode-import-label-test.el --- Named module arguments -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-import-argument-labels ()
  "Match only the corresponding list on a literal import's root file."
  (jai-ts-mode-test-project
      '(("app.jai" . "VERBOSE :: false;
#import \"Draw\"(VERBOSE=true)(LIMIT=2);
D :: #import,file \"modules/Draw.jai\"() /* program */ (LIMIT=3);
#import \"Draw\"(LIMIT=3)(VERBOSE=true);
#import \"Draw\"(PUBLIC=1);
#import,string \"Draw\"(VERBOSE=true);")
        ("modules/Draw.jai" . "#module_parameters(VERBOSE := false)(LIMIT: int = 1);
PUBLIC :: 1;"))
    (goto-char 1)
    (search-forward "#import")
    (search-forward "VERBOSE")
    (should (equal (jai-ts-mode-test-targets "VERBOSE") '(("Draw.jai" 1 19))))
    (dotimes (_ 2)
      (search-forward "LIMIT")
      (should (equal (jai-ts-mode-test-targets "LIMIT") '(("Draw.jai" 1 37)))))
    (dolist (label '("LIMIT" "VERBOSE" "PUBLIC" "VERBOSE"))
      (search-forward label)
      (should-not (jai-ts-mode-test-targets label)))
    (should-not (get-file-buffer (expand-file-name "modules/Draw.jai" root)))
    (with-current-buffer (find-file-noselect (expand-file-name "modules/Draw.jai" root))
      (goto-char 1)
      (insert "// changed\n"))
    (goto-char 1)
    (search-forward "#import")
    (search-forward "VERBOSE")
    (should (equal (jai-ts-mode-test-targets "VERBOSE") '(("Draw.jai" 2 19))))))

(ert-deftest jai-ts-mode-import-argument-references ()
  "Include the named import argument and uses within the declaring module."
  (jai-ts-mode-test-project
      '(("modules/Draw.jai" . "#module_parameters(VERBOSE := false)(LIMIT: int = 1);
#if VERBOSE { show :: 1; }")
        ("app.jai" . "VERBOSE :: false;
#import \"Draw\"(VERBOSE=true)(LIMIT=2);
#import \"Draw\"()(VERBOSE=true);"))
    (let ((jai-ts-mode-reference-scope 'project))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                ((symbol-function 'project-files) (lambda (&rest _) '("app.jai"))))
        (goto-char 1)
        (search-forward "VERBOSE")
        (should (equal (jai-ts-mode-test-targets "VERBOSE" t)
                       '(("app.jai" 2 15) ("Draw.jai" 2 4))))))))

(ert-deftest jai-ts-mode-import-argument-wrapper ()
  "Follow a module consisting of one #load, stopping at ambiguity or cycles."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Draw\"(DEBUG=true);
#import \"Many\"(DEBUG=true);
#import \"Cycle\"(DEBUG=true);")
        ("modules/Draw/module.jai" . "// Wrapper\n#load \"draw.jai\";")
        ("modules/Draw/draw.jai" . "#module_parameters(DEBUG := false);")
        ("modules/Many.jai" . "#load \"Draw/draw.jai\"; #load \"extra.jai\";")
        ("modules/extra.jai" . "#module_parameters(DEBUG := false);")
        ("modules/Cycle.jai" . "#load \"Cycle.jai\";"))
    (goto-char 1)
    (search-forward "DEBUG")
    (should (equal (jai-ts-mode-test-targets "DEBUG") '(("draw.jai" 1 19))))
    (dotimes (_ 2)
      (search-forward "DEBUG")
      (should-not (jai-ts-mode-test-targets "DEBUG")))
    (let ((wrapper (find-file-noselect (expand-file-name "modules/Draw/module.jai" root))))
      (dolist (form '("#if false { #load \"draw.jai\"; }"
                      "Alias :: #load \"draw.jai\";"
                      "#module_parameters(); #load \"draw.jai\";"))
        (with-current-buffer wrapper
          (erase-buffer)
          (insert form))
        (goto-char 1)
        (search-forward "DEBUG")
        (should-not (jai-ts-mode-test-targets "DEBUG"))))))

(provide 'jai-ts-mode-import-label-test)
;;; jai-ts-mode-import-label-test.el ends here
