;;; jai-ts-mode-index-test.el --- Source visibility tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'jai-ts-mode)

(defmacro jai-ts-mode-test-project (files &rest body)
  "Run BODY in the first source buffer in a temporary project of FILES."
  (declare (indent 1))
  `(let* ((root (file-name-as-directory (make-temp-file "jai-test" t)))
          (default-directory root)
          (jai-ts-mode-hook nil)
          (jai-ts-mode-jai-directory (expand-file-name "sdk" root))
          (jai-ts-mode-module-path nil)
          (sources ,files))
     (unwind-protect
         (progn
           (pcase-dolist (`(,path . ,text) sources)
             (make-directory (file-name-directory (expand-file-name path root)) t)
             (write-region text nil path nil 'silent))
           (with-current-buffer (find-file-noselect (expand-file-name (caar sources) root))
             (jai-ts-mode)
             ,@body))
       (dolist (source sources)
         (when-let* ((buf (get-file-buffer (expand-file-name (car source) root))))
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory root t))))

(ert-deftest jai-ts-mode-index-visibility-and-reverse-loads ()
  (jai-ts-mode-test-project
      '(("sub/child.jai" . "#scope_file; a :: 2;")
        ("build.jai" . "#load \"sub/child.jai\"; #load \"lib.jai\"; a :: 1;")
        ("other.jai" . "unrelated :: 3;")
        ("lib.jai" . "#scope_module b :: 3; #scope_file c :: 4; #scope_export d :: 5;"))
    (let ((table (jai-ts-mode-index-visible)))
      (should (= 1 (length (gethash "a" table))))
      (should (equal buffer-file-name (jai-ts-mode-entry-file (car (gethash "a" table)))))
      (should (gethash "b" table))
      (should (gethash "d" table))
      (should-not (gethash "c" table))
      (should-not (gethash "unrelated" table)))))

(ert-deftest jai-ts-mode-index-private-and-filtered-imports ()
  (jai-ts-mode-test-project
      '(("app.jai" . "using,only(x) Lib :: #import \"Stuff\";")
        ("modules/Stuff.jai" . "x :: 1; y :: 2; #scope_module z :: 3; #scope_file q :: 4;"))
    (let ((global (jai-ts-mode-index-visible)) (lib (jai-ts-mode-index-visible "Lib")))
      (should (gethash "x" global))
      (should-not (gethash "y" global))
      (should (gethash "y" lib))
      (should-not (gethash "z" lib))
      (should-not (gethash "q" lib)))))

(ert-deftest jai-ts-mode-index-does-not-cross-shared-dependencies ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"common.jai\";")
        ("other.jai" . "#load \"common.jai\"; unrelated :: 1;")
        ("common.jai" . "shared :: 2;"))
    (let ((table (jai-ts-mode-index-visible)))
      (should (gethash "shared" table))
      (should-not (gethash "unrelated" table)))))

(ert-deftest jai-ts-mode-index-alias-shadow-and-reexports ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"common.jai\"; #scope_file Lib :: #import \"Stuff\"; using, /*c*/ only(x) Lib;")
        ("common.jai" . "Lib :: #import \"Other\";")
        ("modules/Stuff.jai" . "#scope_export #import \"Inner\";")
        ("modules/Inner.jai" . "x :: 1; y :: 2;")
        ("modules/Other.jai" . "unrelated :: 3;"))
    (let ((table (jai-ts-mode-index-visible)) (ns (jai-ts-mode-index-visible "Lib")))
      (should (gethash "x" table))
      (should-not (gethash "y" table))
      (should (gethash "y" ns))
      (should-not (gethash "unrelated" ns)))))

(provide 'jai-ts-mode-index-test)
;;; jai-ts-mode-index-test.el ends here
