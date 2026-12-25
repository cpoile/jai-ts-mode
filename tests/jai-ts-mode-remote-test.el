;;; jai-ts-mode-remote-test.el --- Remote xref regression tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-xref)
(require 'jai-ts-mode-rename)

(defmacro jai-ts-mode-test-remote (files &rest body)
  "Treat the fixture directory as one remote host without requiring SSH."
  (declare (indent 1))
  `(jai-ts-mode-test-project ,files
     (let ((file-name-handler-alist
            (cons (cons (concat "\\`" (regexp-opt (list root (file-truename root))))
                        (lambda (op &rest args)
                          (if (eq op 'file-remote-p) root
                            (let ((file-name-handler-alist (cdr file-name-handler-alist)))
                              (apply op args)))))
                  file-name-handler-alist))
           (jai-ts-mode-xref-fallback-backend nil)
           (jai-ts-mode-reference-scope 'project))
       (cl-letf (((symbol-function 'project-current)
                  (lambda (&rest _) (cons 'transient root)))
                 ((symbol-function 'project-files)
                  (lambda (&rest _) (mapcar (lambda (s) (expand-file-name (car s) root)) sources))))
         (should (file-remote-p buffer-file-name))
         ,@body))))

(ert-deftest jai-ts-mode-remote-field-references ()
  (jai-ts-mode-test-remote
      '(("main.jai" . "Options :: struct { benchmark: bool; }
Other :: struct { benchmark: bool; }
run :: (options: Options, other: Other) {
    options.benchmark = true;
    other.benchmark = false; // options.benchmark
    print(\"benchmark\");
}"))
    (goto-char 1)
    (search-forward "benchmark")
    (let ((refs (xref-backend-references (xref-find-backend) "benchmark")))
      (should (equal (mapcar #'xref-item-location refs)
                     (list (xref-make-file-location buffer-file-name 4 12)))))))

(ert-deftest jai-ts-mode-remote-field-definition ()
  (jai-ts-mode-test-remote
      '(("main.jai" . "Options :: struct { benchmark: bool; }
run :: (options: Options) { options.benchmark = true; }"))
    (goto-char 1)
    (search-forward "options.benchmark")
    (should (equal (mapcar #'xref-item-location
                           (xref-backend-definitions (xref-find-backend) "benchmark"))
                   (list (xref-make-file-location buffer-file-name 1 20))))))

(ert-deftest jai-ts-mode-remote-loaded-file ()
  (jai-ts-mode-test-remote
      '(("main.jai" . "#load \"lib.jai\";\nrun :: () { helper(); }")
        ("lib.jai" . "helper :: () { run(); }"))
    (goto-char 1)
    (search-forward "run")
    (let ((file (expand-file-name "lib.jai" root)))
      (should (equal (mapcar #'xref-item-location (xref-backend-references 'jai-ts-mode "run"))
                     (list (xref-make-file-location file 1 15))))
      (search-forward "helper")
      (should (equal (mapcar #'xref-item-location (xref-backend-definitions 'jai-ts-mode "helper"))
                     (list (xref-make-file-location file 1 0))))
      (should-not (get-file-buffer file)))))

(ert-deftest jai-ts-mode-remote-module-project ()
  (jai-ts-mode-test-remote
      '(("modules/Lib.jai" . "work :: (value: int) {}")
        ("main.jai" . "M :: #import \"Lib\"; main :: () { M.work(42); }"))
    (goto-char 1)
    (let ((hits (xref-backend-references 'jai-ts-mode "work")))
      (should (equal (mapcar #'xref-item-location hits)
                     (list (xref-make-file-location (expand-file-name "main.jai" root) 1 35)))))))

(ert-deftest jai-ts-mode-remote-completion-eldoc ()
  (jai-ts-mode-test-remote
      '(("main.jai" . "M :: #import \"Lib\"; main :: () { M.work(42); }")
        ("modules/Lib.jai" . "work :: (value: int) {}"))
    (goto-char 1)
    (search-forward "Lib")
    (should (member "Lib" (nth 2 (jai-ts-mode-completion-at-point))))
    (search-forward "M.wo")
    (should (test-completion "work" (nth 2 (jai-ts-mode-completion-at-point))))
    (search-forward "42")
    (let (text)
      (jai-ts-mode-eldoc (lambda (s) (setq text s)))
      (should (equal text "work :: (value: int)")))))

(ert-deftest jai-ts-mode-remote-rename ()
  (jai-ts-mode-test-remote
      '(("main.jai" . "main :: () { count := 1; total := count; }"))
    (goto-char 1)
    (search-forward "count")
    (let ((jai-ts-mode-rename--last nil))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "amount"))
                ((symbol-function 'jai-ts-mode-rename--project)
                 (lambda (&rest _) (ert-fail "Expected a lexical rename"))))
        (jai-ts-mode-rename nil))
      (should (equal (buffer-string) "main :: () { amount := 1; total := amount; }"))
      (should (equal (file-truename root) (jai-ts-mode-rename--root nil)))
      (should (equal (cdar (jai-ts-mode-rename--snapshot (file-truename root))) (buffer-string)))
      (jai-ts-mode-undo-rename)
      (should (equal (buffer-string) (cdar sources))))))

(ert-deftest jai-ts-mode-remote-sdk-home ()
  ;; A home-relative setting must expand on the source host. No connection
  ;; is required to check the name passed to the TRAMP handler.
  (with-temp-buffer
    (let ((default-directory "/ssh:jai-test.invalid:/project/")
          (jai-ts-mode-jai-directory "~/Jai/"))
      (should (equal (jai-ts-mode-index-sdk) "/ssh:jai-test.invalid:~/Jai/")))))

(ert-deftest jai-ts-mode-remote-host-boundary ()
  (jai-ts-mode-test-remote '(("main.jai" . "main :: () {}"))
    (let ((outside (make-temp-file "other-host" nil ".jai")))
      (unwind-protect
          (progn
            (should-not (jai-ts-mode-index-resolve (list 'load outside) root))
            (let ((jai-ts-mode-module-path (list (file-name-directory outside))))
              (should-not (jai-ts-mode-index-resolve
                           (list 'module (file-name-base outside)) root))))
        (delete-file outside)))))

(ert-deftest jai-ts-mode-remote-project-fallback ()
  (jai-ts-mode-test-remote '(("main.jai" . "") ("other.jai" . ""))
    (let ((git (cons 'vc (list 'Git root))))
      (cl-letf (((symbol-function 'project-try-vc) (lambda (_) git))
                ((symbol-function 'project-files)
                 (lambda (pr) (if (eq pr git) '("main.jai" "other.jai")
                                '("fd: command not found")))))
        (should (equal (jai-ts-mode-references--files nil (cons 'transient root))
                       (list buffer-file-name (expand-file-name "other.jai" root))))))))

(ert-deftest jai-ts-mode-remote-project-rename ()
  (skip-unless (executable-find "jai"))
  (jai-ts-mode-test-remote
      '(("main.jai" . "#load \"lib.jai\"; main :: () { work(); }")
        ("lib.jai" . "work :: () {}"))
    (goto-char 1)
    (search-forward "work")
    (let ((jai-ts-mode-rename--last nil) trusted)
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "do_work"))
                ((symbol-function 'jai-ts-mode-rename--trust)
                 (lambda (dir) (setq trusted dir))))
        (jai-ts-mode-rename t))
      (should (equal trusted (file-truename root)))
      (should (string-search "do_work();" (buffer-string)))
      (with-current-buffer (get-file-buffer (expand-file-name "lib.jai" trusted))
        (should (equal (buffer-string) "do_work :: () {}")))
      (jai-ts-mode-undo-rename)
      (should (equal (buffer-string) (cdar sources))))))

(ert-deftest jai-ts-mode-remote-absolute-sources ()
  (let ((dir "/ssh:jai-test.invalid:/c/project/src/")
        (jai-ts-mode-jai-directory "/c/Jai/"))
    (cl-letf (((symbol-function 'jai-ts-mode-index--readable-p)
               (lambda (file) (equal file "/ssh:jai-test.invalid:/c/shared/types.jai"))))
      (should (equal (jai-ts-mode-index-resolve '(load "/c/shared/types.jai") dir)
                     "/ssh:jai-test.invalid:/c/shared/types.jai"))
      (should (equal (jai-ts-mode-index-sdk dir) "/ssh:jai-test.invalid:/c/Jai/"))
      (should-not (jai-ts-mode-index-resolve '(load "/ssh:other.invalid:/c/types.jai") dir)))))

(ert-deftest jai-ts-mode-remote-unsaved-dependency ()
  (jai-ts-mode-test-remote
      '(("main.jai" . "#load \"lib.jai\";\nrun :: () { helper(); }")
        ("lib.jai" . "helper :: () { run(); }"))
    (goto-char 1)
    (search-forward "run")
    (should (length= (xref-backend-references 'jai-ts-mode "run") 1))
    (let ((file (expand-file-name "lib.jai" root)))
      (with-current-buffer (find-file-noselect file)
        (erase-buffer)
        (insert "// moved\nhelper :: () {}"))
      (should-not (xref-backend-references 'jai-ts-mode "run"))
      (search-forward "helper")
      (should (equal (mapcar #'xref-item-location (xref-backend-definitions 'jai-ts-mode "helper"))
                     (list (xref-make-file-location file 2 0)))))))

(provide 'jai-ts-mode-remote-test)
;;; jai-ts-mode-remote-test.el ends here
