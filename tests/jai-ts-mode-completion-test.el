;;; jai-ts-mode-completion-test.el --- Completion checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'jai-ts-mode)
(require 'jai-ts-mode-index-test)

(defun jai-ts-mode-test-candidates ()
  "Remove the cursor marker and ask CAPF for matching candidates."
  (goto-char (point-min))
  (search-forward "|")
  (delete-char -1)
  (let* ((before (point)) (result (jai-ts-mode-completion-at-point)))
    (should (= before (point)))
    (when result
      (pcase-let ((`(,beg ,end ,table . ,_) result))
        (should (= before end))
        (all-completions (buffer-substring-no-properties beg end) table)))))

(ert-deftest jai-ts-mode-completion-lexical ()
  (with-temp-buffer
    (insert "foo :: 1; f :: (formal: int) { { forgotten := 0; } found := 1; fo|; forward := 2; }")
    (delay-mode-hooks (jai-ts-mode))
    (let ((items (jai-ts-mode-test-candidates)))
      (dolist (name '("foo" "formal" "found")) (should (member name items)))
      (should-not (member "forgotten" items))
      (should-not (member "forward" items)))))

(ert-deftest jai-ts-mode-completion-namespace ()
  (dolist (prefix '("M." "M.ru"))
    (jai-ts-mode-test-project
        `(("main.jai" . ,(concat "M :: #import \"Lib\"; f :: () { " prefix "| }"))
          ("modules/Lib.jai" . "run :: () {} #scope_module rust :: 2;"))
      (should (equal (jai-ts-mode-test-candidates) '("run"))))))

(ert-deftest jai-ts-mode-completion-paths ()
  (pcase-dolist (`(,source ,want)
                 '(("#import \"Li|" "Lib") ("#import \"Ex|\";" "Extra")
                   ("#import,dir \"src/s|" "sub/") ("#load \"src/a|" "a.jai")
                   ("#import,file \"src/a|\";" "a.jai")))
    (jai-ts-mode-test-project
        `(("app.jai" . ,source) ("src/a.jai" . "") ("src/sub/module.jai" . "")
          ("modules/Lib.jai" . "") ("sdk/modules/Extra/module.jai" . ""))
      (should (member want (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-completion-excludes-text ()
  (dolist (s '("// #import \"B|" "/* foo| */" "s :: \"w|\";" "#import,string \"x|"))
    (with-temp-buffer
      (insert s)
      (delay-mode-hooks (jai-ts-mode))
      (should-not (jai-ts-mode-test-candidates)))))

(ert-deftest jai-ts-mode-feature-opt-outs ()
  (with-temp-buffer
    (let ((jai-ts-mode-enable-completion nil) (jai-ts-mode-enable-eldoc nil))
      (delay-mode-hooks (jai-ts-mode))
      (should-not (memq #'jai-ts-mode-completion-at-point completion-at-point-functions))
      (should-not (memq #'jai-ts-mode-eldoc eldoc-documentation-functions)))))

(provide 'jai-ts-mode-completion-test)
