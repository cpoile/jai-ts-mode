;;; jai-ts-mode-completion-test.el --- Completion checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'jai-ts-mode)
(require 'jai-ts-mode-index-test)

(defun jai-ts-mode-test-candidates ()
  "Remove the cursor marker and ask CAPF for matching candidates."
  (goto-char (point-min))
  (search-forward "|")
  (delete-char -1)
  ;; Standalone snippets should not depend on an SDK on the test runner's PATH.
  (let* ((jai-ts-mode-jai-directory (or jai-ts-mode-jai-directory
                                         (expand-file-name "no-sdk/" default-directory)))
         (before (point)) (result (jai-ts-mode-completion-at-point)))
    (should (= before (point)))
    (when result
      (pcase-let ((`(,beg ,end ,table . ,_) result))
        (should (<= before end))
        (all-completions (buffer-substring-no-properties beg before) table)))))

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
                   ("#import \"Net/Li|" "Lib")
                   ("#import,dir \"src/s|" "sub/") ("#load \"src/a|" "a.jai")
                   ("#import,file \"src/a|\";" "a.jai")))
    (jai-ts-mode-test-project
        `(("app.jai" . ,source) ("src/a.jai" . "") ("src/sub/module.jai" . "")
          ("modules/Net/Lib.jai" . "") ("modules/Lib.jai" . "") ("sdk/modules/Extra/module.jai" . ""))
      (should (member want (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-completion-excludes-text ()
  (dolist (s '("// #import \"B|" "/* foo| */" "foo :: 1; /* fo|" "main :: (cb: (foo: int) -> int) { fo|" "s :: \"w|\";" "#import,string \"x|"))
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

(ert-deftest jai-ts-mode-completion-recovery ()
  (dolist (src '("f :: (foo: int) { fo|" "foo :: 1; s :: #string END\n\"\nEND\n; fo|"))
    (with-temp-buffer
      (insert src) (delay-mode-hooks (jai-ts-mode))
      (should (member "foo" (jai-ts-mode-test-candidates)))))
  (with-temp-buffer
    (insert "foo :: 1; s :: #string END\nfo|\nEND\n;")
    (delay-mode-hooks (jai-ts-mode))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-completion-mid-symbol ()
  (jai-ts-mode-test-project '(("app.jai" . "foo :: 1; fo|o; #load \"fo|o.jai\";") ("foo.jai" . ""))
    (dotimes (_ 2)
      (search-forward "|") (delete-char -1)
      (let ((result (jai-ts-mode-completion-at-point)))
        (should (equal (buffer-substring (car result) (cadr result))
                       (if (= _ 0) "foo" "foo.jai")))))))

(ert-deftest jai-ts-mode-completion-table-buckets-and-overlays ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\"; foo :: 1; bar :: 2; f :: (local_f: int) { f| }")
        ("modules/Lib.jai" . "FooBar :: () {} baz :: 3;"))
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (let* ((cap (jai-ts-mode-completion-at-point))
           (table (nth 2 cap)))
      ;; Prefix, case-insensitive, and empty-prefix (Orderless/flex) queries.
      (let ((completion-ignore-case nil))
        (should (equal (sort (all-completions "f" table) #'string<) '("f" "foo")))
        (should (equal (all-completions "F" table) '("FooBar")))
        (should (equal (all-completions "loc" table) '("local_f"))))
      (let ((completion-ignore-case t))
        (should (equal (sort (all-completions "f" table) #'string<) '("FooBar" "f" "foo"))))
      (let ((all (all-completions "" table)))
        (dolist (name '("FooBar" "baz" "foo" "bar" "f" "local_f"))
          (should (member name all))))
      ;; Removing a base symbol via edit updates bucketed completion.
      (save-excursion
        (goto-char (point-min))
        (search-forward "foo :: 1;")
        (replace-match "fresh :: 1;"))
      (let* ((cap2 (jai-ts-mode-completion-at-point))
             (table2 (nth 2 cap2))
             (completion-ignore-case nil)
             (matches (all-completions "f" table2)))
        (should (member "fresh" matches))
        (should-not (member "foo" matches))))))

(ert-deftest jai-ts-mode-completion-boundaries-do-not-build-buckets ()
  (jai-ts-mode-test-project '(("app.jai" . "foo :: 1; f :: () { f| }"))
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (let* ((cap (jai-ts-mode-completion-at-point))
           (table (nth 2 cap))
           (base (jai-ts-mode-index--view-base (let ((jai-ts-mode-index-typing t))
                                                 (jai-ts-mode-index-view)))))
      (should-not (jai-ts-mode-index--base-buckets base))
      (should-not (funcall table "f" nil '(boundaries . "")))
      (should-not (jai-ts-mode-index--base-buckets base))
      ;; Empty procedure bindings cache hits even when there are zero locals.
      (let ((calls 0) (orig (symbol-function 'jai-ts-mode--bindings-compute)))
        (cl-letf (((symbol-function 'jai-ts-mode--bindings-compute)
                   (lambda (&rest args) (cl-incf calls) (apply orig args))))
          (setq jai-ts-mode--bindings-cache nil)
          (let ((root (jai-ts-mode--binding-root (treesit-node-at (point) 'jai))))
            (should-not (jai-ts-mode--bindings root))
            (should-not (jai-ts-mode--bindings root))
            (should (= 1 calls))))))))

(provide 'jai-ts-mode-completion-test)
