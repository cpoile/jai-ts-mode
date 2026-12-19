;;; jai-ts-mode-validation-test.el --- Dependency validation -*- lexical-binding: t; -*-
(require 'jai-ts-mode-index-test)

(ert-deftest jai-ts-mode-index-retargeted-module-alias ()
  (dolist (source '("#import \"Alias\"; #import \"Lib\";"
                    "#import \"Wrapper\";"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,source)
          ("modules/Wrapper.jai" . "#load \"Lib.jai\"; #load \"Alias.jai\";")
          ("modules/Lib.jai" . "f :: () {}\n")
          ("modules/Other.jai" . "g :: () {}\n"))
      (skip-unless (ignore-errors (make-symbolic-link "Lib.jai" "modules/Alias.jai") t))
      (let* ((view (jai-ts-mode-index-view))
             (base (jai-ts-mode-index--view-base view)))
        (should (member "f" (jai-ts-mode-index-names view)))
        (should-not (member "g" (jai-ts-mode-index-names view)))
        (make-symbolic-link "Other.jai" "modules/Alias.jai" t)
        (setf (jai-ts-mode-index--base-expires base) 0)
        (let ((names (jai-ts-mode-index-names (jai-ts-mode-index-view))))
          (should (member "f" names))
          (should (member "g" names)))))))

(ert-deftest jai-ts-mode-index-disk-to-buffer-preserved-mtime ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\";")
        ("modules/Lib.jai" . "f :: () {}\n"))
    (let* ((view (jai-ts-mode-index-view))
           (base (jai-ts-mode-index--view-base view))
           (file "modules/Lib.jai")
           (time (file-attribute-modification-time (file-attributes file))))
      (should (member "f" (jai-ts-mode-index-names view)))
      (write-region "changed :: () {}\n" nil file nil 'silent)
      (set-file-times file time)
      (find-file-noselect file)
      (setf (jai-ts-mode-index--base-expires base) 0)
      (let ((names (jai-ts-mode-index-names (jai-ts-mode-index-view))))
        (should (member "changed" names))
        (should-not (member "f" names))))))

(provide 'jai-ts-mode-validation-test)
;;; jai-ts-mode-validation-test.el ends here
