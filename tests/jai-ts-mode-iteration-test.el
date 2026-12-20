;;; jai-ts-mode-iteration-test.el --- Navigation on for keywords -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-xref)

(defun jai-ts-mode-test-loop (text)
  "Visit the keyword starting TEXT and return its definition locations."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0))
  (when-let* ((backend (jai-ts-mode-xref-backend)))
    (let ((name (xref-backend-identifier-at-point backend)))
      (should (equal name "for"))
      (mapcar #'xref-item-location (xref-backend-definitions backend name)))))

(ert-deftest jai-ts-mode-iteration-imported ()
  "Follow a restricted generic overload and a block import, including edits."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Storage\";
Other :: struct {}
for_expansion :: (x: Other, b: Code, f: For_Flags, i: Scope, s: Scope) #expand {}
run :: (items: Bag(string), other: Other) {
    for * value, index: items {}
    for other {}
    { #import \"More\"; m: More; for m {} }
}")
        ("modules/Storage.jai" . "Bag :: struct (T: Type) {}
for_expansion :: (using x: *$B/Bag, b: Code, f: For_Flags, i: Scope, s: Scope)
    #expand {}")
        ("modules/More.jai" . "More :: struct {}
for_expansion :: (x: *More, b: Code, f: For_Flags, i: Scope, s: Scope) #expand {}"))
    (let ((file (expand-file-name "modules/Storage.jai" root)))
      (should (equal (jai-ts-mode-test-loop "for * value") (list (xref-make-file-location file 2 0))))
      (should-not (get-file-buffer file))
      (should (equal (jai-ts-mode-test-loop "for other")
                     (list (xref-make-file-location buffer-file-name 3 0))))
      (should (equal (jai-ts-mode-test-loop "for m")
                     (list (xref-make-file-location (expand-file-name "modules/More.jai" root) 2 0))))
      (with-current-buffer (find-file-noselect file)
        (goto-char 1) (insert "// unsaved\n"))
      (should (equal (jai-ts-mode-test-loop "for * value") (list (xref-make-file-location file 3 0))))
      (with-current-buffer (get-file-buffer file)
        (search-forward "#expand") (replace-match "/* #expand */"))
      (should-not (jai-ts-mode-test-loop "for * value")))))

(ert-deftest jai-ts-mode-iteration-local ()
  "A named expansion selects its own macro, without borrowing a default."
  (jai-ts-mode-test-project
      '(("app.jai" . "run :: () {
    Bag :: struct {}
    items: Bag;
    for_expansion :: (x: Bag, b: Code, f: For_Flags, i: Scope, s: Scope) #expand {}
    sparse :: (x: *Bag, b: Code, f: For_Flags, i: Scope, s: Scope) #expand {}
    for items {}
    for :sparse v, n: items {}
    for :unknown items {}
    for :sparse :unknown items {}
    { for_expansion := 0; for item: items {} }
}"))
    (should (equal (jai-ts-mode-test-loop "for items")
                   (list (xref-make-file-location buffer-file-name 4 4))))
    (save-restriction
      (search-forward "for :sparse")
      (narrow-to-region (line-beginning-position) (line-end-position))
      (should (equal (jai-ts-mode-test-loop "for :sparse")
                     (list (xref-make-file-location buffer-file-name 5 4)))))
    (should-not (jai-ts-mode-test-loop "for :unknown"))
    (should-not (jai-ts-mode-test-loop "for :sparse :unknown"))
    (should-not (jai-ts-mode-test-loop "for item:"))))

(ert-deftest jai-ts-mode-iteration-private-receiver ()
  "The declaring module determines an imported value's concrete type."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\";
Item :: struct {}
for_expansion :: (x: Item, b: Code, f: For_Flags, i: Scope, s: Scope) #expand {}
run :: (local: Item) { for values {} for local {} }")
        ("modules/Lib.jai" . "values: Item; #scope_file Item :: struct {}"))
    (should-not (jai-ts-mode-test-loop "for values"))
    (should (equal (jai-ts-mode-test-loop "for local")
                   (list (xref-make-file-location buffer-file-name 3 0))))))

(ert-deftest jai-ts-mode-iteration-declines-uncertain ()
  "Built-ins, unknown receivers and competing macros retain other backends."
  (jai-ts-mode-test-project
      '(("app.jai" . "Bag :: struct {}
Other :: struct {}
for_expansion :: (x: Bag, b: Code, f: For_Flags, i: Scope, s: Scope) #expand {}
for_expansion :: (x: *Bag, b: Code, f: For_Flags, i: Scope, s: Scope) #expand {}
for_expansion :: (x: Other) #expand {}
run :: (items: Bag, other: Other, list: []Bag, unknown: Missing) {
    for items {}
    for other {}
    for list {}
    for unknown {}
    for n: 0..12 {}
}"))
    (dolist (text '("for list" "for n:" "for items" "for unknown" "for other"))
      (ert-info (text)
        (should-not (jai-ts-mode-test-loop text))
        (let ((xref-backend-functions (list #'jai-ts-mode-xref-backend (lambda () 'other))))
          (should (eq (xref-find-backend) 'other)))
        (should-not (xref-backend-definitions 'jai-ts-mode "for"))))))

(provide 'jai-ts-mode-iteration-test)
;;; jai-ts-mode-iteration-test.el ends here
