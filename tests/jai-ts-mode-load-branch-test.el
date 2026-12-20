;;; jai-ts-mode-load-branch-test.el --- Mutually exclusive load paths -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-load-branch--parent
  "#if A { #load \"a.jai\"; } else #if B { #load \"b.jai\"; } else { #load \"c.jai\"; }
parent :: (p: S) { p.value; }")

(defconst jai-ts-mode-load-branch--leaf
  "S :: struct { value: *V; }
V :: struct { field: int; }
go :: (v: *S) { v.value.field; }")

(ert-deftest jai-ts-mode-load-branch-receivers ()
  "Resolve only the leaf's own struct, even after warming another view."
  (jai-ts-mode-test-project
      (cons (cons "main.jai" jai-ts-mode-load-branch--parent)
            (mapcar (lambda (file) (cons file jai-ts-mode-load-branch--leaf))
                    '("a.jai" "b.jai" "c.jai")))
    (let ((jai-ts-mode-entry-file buffer-file-name)
          (jai-ts-mode-reference-scope 'application))
      (search-forward "p: S")
      (should (length= (jai-ts-mode-test-targets "S") 3))
      (dolist (file '("c.jai" "a.jai" "b.jai"))
        (with-current-buffer (find-file-noselect file)
          (jai-ts-mode)
          (search-forward "v: *S")
          (should (equal (jai-ts-mode-test-targets "S") (list (list file 1 0))))
          (should (equal (sort (mapcar #'car (jai-ts-mode-test-targets "S" t)) #'string<)
                         (list file "main.jai")))
          (search-forward "value.field")
          (should (equal (jai-ts-mode-test-targets "field") (list (list file 2 14))))
          (should (equal (mapcar #'car (jai-ts-mode-test-targets "field" t)) (list file)))
          (let ((cap (jai-ts-mode-completion-at-point)))
            (should (equal (all-completions "fi" (nth 2 cap)) '("field"))))))
      (should (length= (jai-ts-mode-test-targets "S") 3))
      (search-forward "p.value")
      (should-not (jai-ts-mode-test-targets "value")))))

(ert-deftest jai-ts-mode-load-branch-ambiguous ()
  "A second load path or independent conditional prevents disambiguation."
  (dolist (parent '("#load \"a.jai\"; #load \"b.jai\";"
                    "#if A { #load \"a.jai\"; } #if B { #load \"b.jai\"; }"
                    "#if A { #load \"a.jai\"; } else { #load \"b.jai\"; } #load \"a.jai\";"
                    "#if A { #load \"a.jai\"; } else { #load \"b.jai\"; } #load \"extra.jai\";"))
    (jai-ts-mode-test-project
        (list (cons "main.jai" parent) (cons "a.jai" jai-ts-mode-load-branch--leaf)
              (cons "b.jai" jai-ts-mode-load-branch--leaf) '("extra.jai" . "#load \"b.jai\";"))
      (let ((jai-ts-mode-entry-file buffer-file-name))
        (with-current-buffer (find-file-noselect "a.jai")
          (jai-ts-mode)
          (search-forward "v: *S")
          (should (length= (jai-ts-mode-test-targets "S") 2)))))))

(ert-deftest jai-ts-mode-load-branch-empty-leaf ()
  "A previously empty file may introduce a sibling type in an unsaved edit."
  (jai-ts-mode-test-project
      (list (cons "main.jai" "#if A { #load \"a.jai\"; } else { #load \"b.jai\"; }")
            '("a.jai" . "") (cons "b.jai" jai-ts-mode-load-branch--leaf))
    (with-current-buffer (find-file-noselect "a.jai")
      (jai-ts-mode)
      (jai-ts-mode-index-view)
      (insert jai-ts-mode-load-branch--leaf)
      (search-backward "v: *S") (forward-char 5)
      (should (equal (jai-ts-mode-test-targets "S") '(("a.jai" 1 0)))))))

(ert-deftest jai-ts-mode-load-branch-new-alias ()
  "An extra spelling can make a cached proof invalid with the same file list."
  (jai-ts-mode-test-project
      (list (cons "main.jai" "#load \"optional.jai\"; #if A { #load \"a.jai\"; } else { #load \"b.jai\"; }")
            (cons "a.jai" jai-ts-mode-load-branch--leaf)
            (cons "b.jai" jai-ts-mode-load-branch--leaf))
    (let ((jai-ts-mode-entry-file buffer-file-name))
      (with-current-buffer (find-file-noselect "a.jai")
        (jai-ts-mode)
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 1))
        (condition-case nil
            (make-symbolic-link "b.jai" "optional.jai")
          (file-error (ert-skip "Symbolic links unavailable")))
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 2))
        (delete-file "optional.jai")
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 1))))))

(ert-deftest jai-ts-mode-load-branch-edits ()
  "Unsaved parent and scope edits must invalidate the branch decision."
  (jai-ts-mode-test-project
      (list (cons "main.jai" "#if A { #load \"a.jai\"; } else { #load \"b.jai\"; }")
            (cons "a.jai" jai-ts-mode-load-branch--leaf)
            (cons "b.jai" jai-ts-mode-load-branch--leaf))
    (let ((parent (current-buffer)) (jai-ts-mode-index-typing t))
      (with-current-buffer (find-file-noselect "a.jai")
        (jai-ts-mode)
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 1))
        (with-current-buffer parent (search-forward "else") (replace-match "#if B"))
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 2))
        (with-current-buffer (find-file-noselect "b.jai") (insert "#scope_file "))
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 1))
        (with-current-buffer (find-file-noselect "b.jai")
          (goto-char 1) (search-forward "#scope_file") (replace-match "#scope_module"))
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 2))
        (with-current-buffer parent (goto-char 1) (search-forward "#if B") (replace-match "else"))
        (should (length= (jai-ts-mode-index-get "S" (jai-ts-mode-index-view)) 1))))))

(provide 'jai-ts-mode-load-branch-test)
;;; jai-ts-mode-load-branch-test.el ends here
