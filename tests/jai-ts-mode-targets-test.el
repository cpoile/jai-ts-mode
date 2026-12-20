;;; jai-ts-mode-targets-test.el --- Semantic jump round trips -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-xref)

(defun jai-ts-mode-test-targets (word &optional refs)
  "Extract file, line and zero-based column of WORD's targets at point."
  (mapcar (lambda (hit)
            (let ((loc (xref-item-location hit)))
              (list (file-name-nondirectory (xref-file-location-file loc))
                    (xref-file-location-line loc) (xref-file-location-column loc))))
          (if refs (xref-backend-references 'jai-ts-mode word)
            (xref-backend-definitions 'jai-ts-mode word))))

(ert-deftest jai-ts-mode-targets-struct-parameters ()
  "A pointer to a bare struct still identifies its parameter declarations."
  (jai-ts-mode-test-project
      '(("main.jai" . "#load \"table.jai\";
Key_Type :: int;
table_find :: (table: *Table, key: table.Key_Type) -> (success: bool, table.Value_Type) {
    dummy: table.Value_Type;
    n := table.N;
}
other :: (table: Other) { k: table.Key_Type; }
special :: (table: Table(Key_Type=string, Value_Type=int)) { k: table.Key_Type; }")
        ("table.jai" . "Table :: struct (Key_Type: Type, Value_Type: Type, $N: int = 4,
                 hash: (Key_Type) -> u32 = null) {
    Entry :: struct { key: Key_Type; value: Value_Type; }
}
Other :: struct (Key_Type: Type) {}"))
    (let ((jai-ts-mode-reference-scope 'application)
          (uses '(("main.jai" 3 41) ("main.jai" 8 25) ("main.jai" 8 70)
                  ("table.jai" 2 24) ("table.jai" 3 27))))
      (goto-char 1)
      (forward-line 2) (move-to-column 42)
      (should (equal '(("table.jai" 1 17)) (jai-ts-mode-test-targets "Key_Type")))
      (should (equal uses (jai-ts-mode-test-targets "Key_Type" t)))
      (dotimes (_ 2)
        (search-forward "table.Value_Type")
        (should (equal '(("table.jai" 1 33)) (jai-ts-mode-test-targets "Value_Type"))))
      (search-forward "table.N")
      (should (equal '(("table.jai" 1 52)) (jai-ts-mode-test-targets "N")))
      (search-forward "table.Key_Type")
      (should (equal '(("table.jai" 5 17)) (jai-ts-mode-test-targets "Key_Type")))
      (should-not (get-file-buffer (expand-file-name "table.jai")))
      (with-current-buffer (find-file-noselect "table.jai")
        (jai-ts-mode)
        (goto-char 1) (search-forward "Key_Type")
        (should (equal uses (jai-ts-mode-test-targets "Key_Type" t)))
        (search-forward "key: Key_Type")
        (should (equal '(("table.jai" 1 17)) (jai-ts-mode-test-targets "Key_Type")))))))

(ert-deftest jai-ts-mode-targets-struct-parameter-shadowing ()
  (jai-ts-mode-test-project
      '(("main.jai" . "V :: struct { T: int; }
S :: struct (T: Type, cb: (T: int) -> int) {
    Inner :: struct { T :: string; x: T; }
    f :: (using v: V) { z := T; }
    y: T;
}
outer :: ($T: Type) {
    Local :: struct (T: Type) { item: T; }
    n: T;
}"))
    (goto-char 1)
    (dolist (case '(("cb: (T" 2 27) ("x: T" 3 22) ("z := T" 1 14)
                    ("y: T" 2 13) ("item: T" 8 21) ("n: T" 7 11)))
      (search-forward (car case))
      (ert-info ((car case))
        (should (equal (list (cons "main.jai" (cdr case))) (jai-ts-mode-test-targets "T")))))))

(ert-deftest jai-ts-mode-targets-label-round-trips ()
  (jai-ts-mode-test-project
      '(("main.jai" . "#load \"lib.jai\";\nmain :: (flag: bool) {\n pick(flag = flag);\n v := V.{flag = flag};\n v.flag;\n pick(flag = \"x\");\n}")
        ("lib.jai" . "flag :: 1;\nV :: struct { flag: bool; }\npick :: (\n  flag: bool) {\n    print(flag);\n}\npick :: (flag: string) {}"))
    (let ((jai-ts-mode-reference-scope 'application)
          (fields '(("main.jai" 4 9) ("main.jai" 5 3)))
          (args '(("lib.jai" 5 10) ("main.jai" 3 6))))
      (goto-char 1)
      (search-forward "pick(flag")
      (should (equal '(("lib.jai" 4 2)) (jai-ts-mode-test-targets "flag")))
      (should (equal args (jai-ts-mode-test-targets "flag" t)))
      (search-forward "flag")
      (should (equal '(("main.jai" 2 9)) (jai-ts-mode-test-targets "flag")))
      (search-forward "V.{flag")
      (should (equal '(("lib.jai" 2 14)) (jai-ts-mode-test-targets "flag")))
      (should (equal fields (jai-ts-mode-test-targets "flag" t)))
      (search-forward "v.flag")
      (should (equal fields (jai-ts-mode-test-targets "flag" t)))
      (search-forward "pick(flag")
      (should (equal '(("lib.jai" 7 9)) (jai-ts-mode-test-targets "flag")))
      (with-current-buffer (find-file-noselect "lib.jai")
        (jai-ts-mode)
        (goto-char 1) (search-forward "flag")
        (should-not (jai-ts-mode-test-targets "flag" t))
        (search-forward "flag")
        (should (equal fields (jai-ts-mode-test-targets "flag" t)))
        (search-forward "flag")
        (should (equal args (jai-ts-mode-test-targets "flag" t)))
        (search-forward "flag")
        (should (equal args (jai-ts-mode-test-targets "flag" t)))))))

(ert-deftest jai-ts-mode-targets-qualified-call-and-unknown-labels ()
  (jai-ts-mode-test-project
      '(("main.jai" . "M :: #import \"M\"; flag :: 42;\nmain :: () { M.pick(flag = true); unknown(flag = 2); v := Bad.{flag = 3}; }")
        ("modules/M.jai" . "pick :: (flag: string) {}\npick :: (flag: bool) {}"))
    (goto-char 1)
    (search-forward "M.pick")
    (should (equal '(("M.jai" 2 0)) (jai-ts-mode-test-targets "pick")))
    (search-forward "flag")
    (should (equal '(("M.jai" 2 9)) (jai-ts-mode-test-targets "flag")))
    (dotimes (_ 2)
      (search-forward "flag")
      (should-not (jai-ts-mode-test-targets "flag")))))

(ert-deftest jai-ts-mode-targets-overloads-preserve-ambiguity ()
  (jai-ts-mode-test-project
      '(("main.jai" . "pick :: (x: string) {}\npick :: (x: bool) {}\nmain :: () { pick(true); pick(unknown); }"))
    (goto-char 1)
    (search-forward "{ pick")
    (should (equal '(("main.jai" 2 0)) (jai-ts-mode-test-targets "pick")))
    (search-forward "pick")
    (should (equal '(("main.jai" 1 0) ("main.jai" 2 0)) (jai-ts-mode-test-targets "pick")))))

(ert-deftest jai-ts-mode-targets-inferred-initializer ()
  (jai-ts-mode-test-project
      '(("main.jai" . "V :: struct { x: int; }\nmain :: (x: int) { y: V = .{x = x}; }"))
    (goto-char 1) (search-forward ".{x")
    (should (equal '(("main.jai" 1 14)) (jai-ts-mode-test-targets "x")))
    (search-forward "x")
    (should (equal '(("main.jai" 2 9)) (jai-ts-mode-test-targets "x")))))

(ert-deftest jai-ts-mode-targets-local-overloads ()
  (jai-ts-mode-test-project
      '(("main.jai" . "main :: () {\n f :: (x: int) { use(x); }\n f :: (x: bool) { use(x); }\n f(x = 1);\n f(x = true);\n}"))
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (ert-fail "Escaped local scope"))))
      (goto-char 1) (search-forward "f")
      (should (equal '(("main.jai" 4 1)) (jai-ts-mode-test-targets "f" t)))
      (search-forward "x")
      (should (equal '(("main.jai" 2 21) ("main.jai" 4 3)) (jai-ts-mode-test-targets "x" t)))
      (search-forward "\n f(") (backward-char)
      (should (equal '(("main.jai" 2 1)) (jai-ts-mode-test-targets "f")))
      (should (equal '(("main.jai" 4 1)) (jai-ts-mode-test-targets "f" t)))
      (search-forward "\n f(") (backward-char)
      (should (equal '(("main.jai" 3 1)) (jai-ts-mode-test-targets "f"))))))

(ert-deftest jai-ts-mode-targets-field-wont-jump-to-global ()
  (jai-ts-mode-test-project
      '(("main.jai" . "x :: 1; V :: struct { x: int; } main :: () { v := V.{x = 2}; }"))
    (goto-char 1) (search-forward "{ x")
    (should (equal '(("main.jai" 1 22)) (jai-ts-mode-test-targets "x")))))

(ert-deftest jai-ts-mode-targets-narrowed-local-label ()
  (jai-ts-mode-test-project
      '(("main.jai" . "f :: (x: int) { use(x); }\nmain :: () {\n f :: (x: int) { use(x); }\n f(x = 1);\n}"))
    (goto-char 1) (search-forward "f(x")
    (save-restriction
      (narrow-to-region (line-beginning-position) (line-end-position))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (ert-fail "Escaped local scope"))))
        (should (equal '(("main.jai" 3 21) ("main.jai" 4 3)) (jai-ts-mode-test-targets "x" t)))))))

(cl-defmethod xref-backend-references ((_backend (eql jai-test-label-fallback)) name)
  (list name))

(ert-deftest jai-ts-mode-targets-different-explicit-identifier ()
  (jai-ts-mode-test-project
      '(("main.jai" . "main :: () { f :: (x: int, y: int) {} f(x = 1, y = 2); }"))
    (goto-char 1) (search-forward "f(x")
    (let ((jai-ts-mode-xref-fallback-backend 'jai-test-label-fallback))
      (should (equal '("y") (xref-backend-references 'jai-ts-mode "y"))))))

(provide 'jai-ts-mode-targets-test)
;;; jai-ts-mode-targets-test.el ends here
