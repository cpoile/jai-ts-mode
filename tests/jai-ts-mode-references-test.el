;;; jai-ts-mode-references-test.el --- Source-aware references -*- lexical-binding: t; -*-
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-references)

(ert-deftest jai-ts-mode-references-application ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"a.jai\"; #load \"b.jai\";\nrun :: () {}\nmain :: () { run(); }")
        ("a.jai" . "f :: () { run(); } // run()\ng :: (run: int) { print(run); }")
        ("b.jai" . "#scope_file run :: () {} h :: () { run(); }"))
    (goto-char 1) (search-forward "run")
    (let ((before (point)) (refs (xref-backend-references 'jai-ts-mode "run")))
      (should (= before (point)))
      (should (equal (mapcar (lambda (ref) (xref-file-location-line (xref-item-location ref))) refs)
                     '(1 3))))
    (with-current-buffer (find-file-noselect "a.jai") (erase-buffer) (insert "// run()"))
    (should (length= (xref-backend-references 'jai-ts-mode "run") 1))))

(ert-deftest jai-ts-mode-references-unsaved-alias ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"a.jai\"; run :: () {}")
        ("a.jai" . "f :: () { run(); }")
        ("alias.jai" . ""))
    (skip-unless (ignore-errors (make-symbolic-link "a.jai" "alias.jai" t) t))
    (let ((jai-ts-mode-reference-scope 'application))
      (goto-char 1) (search-forward "run")
      (with-current-buffer (find-file-noselect "alias.jai")
        (erase-buffer) (insert "unsaved :: () {}\n"))
      (should (gethash "unsaved" (jai-ts-mode-index-visible)))
      (should-not (xref-backend-references 'jai-ts-mode "run")))))

(ert-deftest jai-ts-mode-references-unopened-overload ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"lib.jai\"; main :: () { pick(true); }")
        ("lib.jai" . "pick :: (x: bool) {}\npick :: (x: string) {}\nuse :: () { pick(true); }"))
    (let ((jai-ts-mode-reference-scope 'application))
      (goto-char 1) (search-forward "pick")
      (let ((refs (xref-backend-references 'jai-ts-mode "pick")))
        (should (equal (mapcar (lambda (ref) (xref-file-location-line (xref-item-location ref)))
                               refs)
                       '(1 3))))
      (should-not (get-file-buffer (expand-file-name "lib.jai"))))))

(ert-deftest jai-ts-mode-references-members ()
  (jai-ts-mode-test-project
      '(("app.jai" . "V :: struct { x: int; } W :: struct { x: int; }\nmain :: (v: V,w: W) { v.x; w.x; }"))
    (goto-char 1) (search-forward "x:")
    (backward-char)
    (let ((refs (xref-backend-references 'jai-ts-mode "x")))
      (should (length= refs 1))
      (should (= 24 (xref-file-location-column (xref-item-location (car refs))))))))

(ert-deftest jai-ts-mode-references-project ()
  (jai-ts-mode-test-project
      '(("modules/Lib.jai" . "run :: () {}")
        ("app.jai" . "M :: #import \"Lib\"; main :: () { M.run(); }")
        ("other.jai" . "run :: () {} other :: () { run(); }"))
    (let ((jai-ts-mode-reference-scope 'project))
      (goto-char 1)
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                ((symbol-function 'project-files) (lambda (&rest _) '("app.jai" "other.jai"))))
        (let ((refs (xref-backend-references 'jai-ts-mode "run")))
          (should (length= refs 1))
          (should (equal "app.jai" (file-name-nondirectory
                                    (xref-file-location-file (xref-item-location (car refs)))))))))))

(ert-deftest jai-ts-mode-references-imported-alias ()
  (jai-ts-mode-test-project
      '(("modules/Lib.jai" . "run :: () {}")
        ("app.jai" . "#import \"Alias\"; main :: () { run(); }"))
    (skip-unless (ignore-errors (make-symbolic-link "Lib.jai" (expand-file-name "modules/Alias.jai" root)) t))
    (make-symbolic-link "app.jai" (expand-file-name "second.jai" root))
    (let ((jai-ts-mode-reference-scope 'project))
      (goto-char 1)
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                ((symbol-function 'project-files) (lambda (&rest _) '("app.jai" "second.jai"))))
        (should (length= (xref-backend-references 'jai-ts-mode "run") 1))))))

(ert-deftest jai-ts-mode-references-overloads ()
  (jai-ts-mode-test-project
      '(("app.jai" . "run :: (a: int) {}\nrun :: (s: string) {}\nmain :: () { run(3);\n run(\"x\"); }"))
    (goto-char 1)
    (let ((hits (xref-backend-references 'jai-ts-mode "run")))
      (should (equal '(3) (mapcar (lambda (x) (xref-file-location-line (xref-item-location x))) hits))))))

(ert-deftest jai-ts-mode-references-single-discovery ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"a.jai\"; #load \"b.jai\"; run :: () {}")
        ("a.jai" . "f :: () { run(); }") ("b.jai" . "g :: () { run(); }"))
    (goto-char 1) (search-forward "run")
    (let ((count 0) (fn (symbol-function 'jai-ts-mode-index--discover)))
      (cl-letf (((symbol-function 'jai-ts-mode-index--discover)
                 (lambda () (cl-incf count) (funcall fn))))
        (should (length= (xref-backend-references 'jai-ts-mode "run") 2))
        (should (= count 1))))))

(provide 'jai-ts-mode-references-test)
