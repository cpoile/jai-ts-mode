;;; jai-ts-mode-local-import-test.el --- Imports in procedure bodies -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-eldoc)

(ert-deftest jai-ts-mode-local-import-table-definition ()
  "A real type wins without consulting a text backend that also sees comments."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Basic\";
f :: () {
    #import \"Hash_Table\";
    table: Table(string, string);
    operator [] :: (table: *Table, key: string) -> string { return \"\"; }
}")
        ("modules/Basic.jai" . "// Table: table_clear, table_reset\narray_reset :: () {}")
        ("modules/Hash_Table.jai" . "// A hash table.\nTable :: struct (K: Type, V: Type) { count: int; }"))
    (let ((case-fold-search nil)
          ;; No such backend exists.  Falling back would fail the test.
          (jai-ts-mode-xref-fallback-backend 'unexpected-fallback)
          (jai-ts-mode-reference-scope 'application))
      (dolist (text '("table: Table" "*Table"))
        (search-forward text)
        (let* ((backend (xref-find-backend))
               (defs (xref-backend-definitions backend (xref-backend-identifier-at-point backend))))
          (should (eq backend 'jai-ts-mode))
          (should (length= defs 1))
          (let ((loc (xref-item-location (car defs))))
            (should (equal (expand-file-name "modules/Hash_Table.jai")
                           (xref-file-location-file loc)))
            (should (= 2 (xref-file-location-line loc)))
            (should (zerop (xref-file-location-column loc))))))
      (should (equal '(4 5) (mapcar (lambda (x) (xref-file-location-line (xref-item-location x)))
                                    (xref-backend-references 'jai-ts-mode "Table")))))))

(ert-deftest jai-ts-mode-local-import-tools ()
  (jai-ts-mode-test-project
      '(("app.jai" . "f :: () { #import,dir \"lib\"; x: Box; x.|; make_box(1); }")
        ("lib/module.jai" . "#load \"types.jai\"; #scope_module Hidden :: struct { item: int; }")
        ("lib/types.jai" . "Box :: struct { child: Hidden; }\nmake_box :: (n: int) -> Box {}"))
    (should (equal '("child") (jai-ts-mode-test-candidates)))
    (insert "child.")
    (should (test-completion "item" (nth 2 (jai-ts-mode-completion-at-point))))
    (insert "item")
    (search-forward "make_box(")
    (let (sig)
      (jai-ts-mode-eldoc (lambda (s) (setq sig s)))
      (should (string-match-p "make_box :: (n: int)" sig)))
    (backward-char)
    (let* ((cap (jai-ts-mode-completion-at-point))
           (doc (plist-get (nthcdr 3 cap) :company-doc-buffer)))
      (should (test-completion "make_box" (nth 2 cap)))
      (should (string-search "types.jai" (with-current-buffer (funcall doc "make_box") (buffer-string))))
      (should-not (test-completion "Hidden" (nth 2 cap))))))

(ert-deftest jai-ts-mode-local-import-isolation ()
  (jai-ts-mode-test-project
      '(("app.jai" . "f :: () { #import,file \"local.jai\"; Only; { Only := 2; Only; } }
g :: () { // #import,file \"local.jai\";
    Alias :: #import,file \"local.jai\"; Only; }")
        ("local.jai" . "Only :: 1;"))
    (let ((case-fold-search nil) (jai-ts-mode-xref-fallback-backend nil))
      (search-forward "Only;") (backward-char)
      (should (length= (xref-backend-definitions 'jai-ts-mode "Only") 1))
      (search-forward "Only;") (backward-char)
      (should (jai-ts-mode-xref-local-p "Only"))
      (search-forward "Only;") (backward-char)
      (should-not (xref-backend-definitions 'jai-ts-mode "Only"))
      (should-not (test-completion "Only" (nth 2 (jai-ts-mode-completion-at-point)))))))

(ert-deftest jai-ts-mode-local-import-type-context ()
  (pcase-dolist (`(,source ,expected)
                 '(("Alias :: Box; x: Alias; x.|;" "child")
                   ("local :: () -> Box {} local().|;" "child")
                   ("x: Wrap(Box); x.value.|;" "child")
                   ("New(Box).|;" "child")
                   ("NewWrapper(Box).value.|;" "child")
                   ("Local :: struct { thing: Box; } x: Local; x.thing.|;" "child")
                   ("Local :: struct { using thing: Box; } x: Local; x.ch|;" "child")
                   ("x: Color = .|;" "RED")
                   ("x: Color; x = .|;" "RED")
                   ("local :: () -> Color { return .|; }" "RED")))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "f :: () { #import \"Lib\"; " source " }"))
          ("modules/Lib.jai" . "Box :: struct { child: int; }
Wrap :: struct (T: Type) { value: T; } Color :: enum { RED; }
New :: ($T: Type) -> *T {} NewWrapper :: ($T: Type) -> Wrap(T) {}"))
      (ert-info (source) (should (equal (list expected) (jai-ts-mode-test-candidates)))))))

(ert-deftest jai-ts-mode-local-import-edited ()
  (jai-ts-mode-test-project
      '(("app.jai" . "f :: () { { #import \"One\"; name; } { name; } }")
        ("modules/One.jai" . "name_one :: 1;")
        ("modules/Two.jai" . "name_two :: 2;"))
    (let ((case-fold-search nil) (jai-ts-mode-xref-fallback-backend nil))
      (dolist (lib '("One" "Two"))
        (goto-char 1)
        (search-forward "#import \"")
        (delete-char 3) (insert lib)
        (search-forward "name")
        (should (equal (list (concat "name_" (downcase lib)))
                       (all-completions "name" (nth 2 (jai-ts-mode-completion-at-point)))))
        (search-forward "name")
        (should-not (all-completions "name" (nth 2 (jai-ts-mode-completion-at-point))))))))

(provide 'jai-ts-mode-local-import-test)
;;; jai-ts-mode-local-import-test.el ends here
