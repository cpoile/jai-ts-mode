;;; jai-ts-mode-index-test.el --- Source visibility tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'jai-ts-mode)
(require 'jai-ts-mode-index)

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

(defun jai-ts-mode-test-replace-link (target link)
  "Replace a fixture file or symlink at LINK with a link to TARGET.
Windows cannot overwrite the existing path in `make-symbolic-link'."
  (delete-file link)
  (make-symbolic-link target link))

(ert-deftest jai-ts-mode-index-ignore-temporary-scan-buffer ()
  (jai-ts-mode-test-project '(("main.jai" . "") ("lib.jai" . "x :: 1;"))
    (let* ((file (expand-file-name "lib.jai" root))
           (jai-ts-mode-index--buffers (jai-ts-mode-index--buffer-table))
           (version (jai-ts-mode-index--version file)))
      (with-temp-buffer
        (let ((buffer-file-name file))
          (should (equal version (jai-ts-mode-index--version file))))))))

(ert-deftest jai-ts-mode-index-multiple-constants-and-enum-type ()
  (with-temp-buffer
    (insert "A, B :: First, Second; Color :: enum u8 { RED; }")
    (treesit-parser-create 'jai)
    (let ((entries (jai-ts-mode-index--scan nil)))
      (should (equal '("A" "B" "Color") (mapcar #'jai-ts-mode-entry-name entries)))
      (should (equal '("First" "Second" "u8") (mapcar #'jai-ts-mode-entry-type entries))))))

(ert-deftest jai-ts-mode-index-wide-fields ()
  (with-temp-buffer
    (insert "a,b,c,d,e,f,g,h,i,j,k,l,m :: A,B,C,D,E,F,G,H,I,J,K,L,M;")
    (treesit-parser-create 'jai)
    (let ((entries (jai-ts-mode-index--scan nil)))
      (should (= 13 (length entries)))
      (dolist (e entries)
        (should (eq (jai-ts-mode-entry-summary e) (jai-ts-mode-entry-summary (car entries))))
        (should (equal (upcase (jai-ts-mode-entry-name e)) (jai-ts-mode-entry-type e)))))))

(ert-deftest jai-ts-mode-index-multiple-imports ()
  (with-temp-buffer
    (insert "A, B :: #import \"First\", #import \"Second\"; C, D :: A, #import \"Third\";")
    (treesit-parser-create 'jai)
    (should (equal '((module "First") (module "Second") nil (module "Third"))
                   (mapcar #'jai-ts-mode-entry-spec (jai-ts-mode-index--scan nil))))))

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

(ert-deftest jai-ts-mode-index-sibling-entry-loads ()
  (jai-ts-mode-test-project
      '(("src/unit.jai" . "work :: () { NewArray(); }")
        (".projectile" . "")
        ("src/main.jai" . "unrelated :: 1;")
        ("tests/main.jai" . "#import \"Basic\"; #load \"suite.jai\";")
        ("tests/suite.jai" . "#load \"../src/unit.jai\";")
        ("other/main.jai" . "// #load \"../src/unit.jai\";\nwrong :: 1;")
        ("sdk/modules/Basic/module.jai" . "NewArray :: () {}"))
    (goto-char (point-min))
    (search-forward "NewArray")
    (backward-char)
    (cl-flet ((defs () (xref-backend-definitions 'jai-ts-mode "NewArray")))
      (should (equal (mapcar #'xref-item-location (defs))
                     (list (xref-make-file-location
                            (expand-file-name "sdk/modules/Basic/module.jai" root) 1 0))))
      (let ((table (jai-ts-mode-index-visible)))
        (should-not (gethash "unrelated" table))
        (should-not (gethash "wrong" table)))
      (with-current-buffer (find-file-noselect (expand-file-name "tests/suite.jai" root))
        (erase-buffer))
      (should-not (defs)))))

(ert-deftest jai-ts-mode-index-sibling-entry-precedence ()
  (jai-ts-mode-test-project
      '(("src/unit.jai" . "")
        ("jails.json" . "{}")
        ("a/main.jai" . "#load \"../src/unit.jai\"; a :: 1;")
        ("b/main.jai" . "#load \"../src/unit.jai\"; b :: 2;"))
    ;; Two applications load this source.  Don't merge them or guess.
    (let ((table (jai-ts-mode-index-visible)))
      (should-not (gethash "a" table))
      (should-not (gethash "b" table)))
    (let ((jai-ts-mode-entry-file (expand-file-name "a/main.jai" root)))
      (should (gethash "a" (jai-ts-mode-index-visible))))
    (write-region "" nil (expand-file-name "b/main.jai" root) nil 'silent)
    (write-region "#load \"unit.jai\"; nearby :: 3;" nil "main.jai" nil 'silent)
    (let ((table (jai-ts-mode-index-visible)))
      (should (gethash "nearby" table))
      (should-not (gethash "a" table)))))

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

(ert-deftest jai-ts-mode-index-typing-refresh ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"dep.jai\";") ("dep.jai" . "old :: 1;"))
    (let ((jai-ts-mode-index-typing t)
          (dep (find-file-noselect "dep.jai")))
      (should (gethash "old" (jai-ts-mode-index-visible)))
      (goto-char (point-max)) (insert " current :: 2;")
      (cl-letf (((symbol-function 'jai-ts-mode-index--dependencies)
                 (lambda (&rest _) (error "Unexpected traversal"))))
        (should (gethash "current" (jai-ts-mode-index-visible))))
      (with-current-buffer dep (erase-buffer) (insert "new :: 3;"))
      (should (gethash "new" (jai-ts-mode-index-visible)))
      (should-not (gethash "old" (jai-ts-mode-index-visible)))
      (erase-buffer)
      (should-not (gethash "new" (jai-ts-mode-index-visible))))))

(ert-deftest jai-ts-mode-index-alias-invalidation ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"common.jai\"; #scope_file using Lib;")
        ("common.jai" . "Lib :: #import \"Stuff\";")
        ("modules/Stuff.jai" . "x :: 1;"))
    (let ((jai-ts-mode-index-typing t))
      (dolist (ns '(nil "Lib")) (should (gethash "x" (jai-ts-mode-index-visible ns))))
      (goto-char (point-max)) (insert " Lib :: 1;")
      (dolist (ns '(nil "Lib")) (should-not (gethash "x" (jai-ts-mode-index-visible ns)))))))

(ert-deftest jai-ts-mode-index-body-edits ()
  (jai-ts-mode-test-project
      '(("app.jai" . "main :: () { v: V; v.x; } V :: struct { x: int; }"))
    (let ((jai-ts-mode-index-typing t))
      (goto-char 1) (search-forward "v: V;")
      (jai-ts-mode-index-visible)
      (insert "  \n  ")
      (cl-letf (((symbol-function 'jai-ts-mode-index--scan)
                 (lambda (&rest _) (error "Unnecessary body rescan"))))
        (let ((entry (car (gethash "V" (jai-ts-mode-index-visible)))))
          (should (equal "x" (jai-ts-mode-entry-name (car (jai-ts-mode-types--members entry)))))))
      (insert "} renamed :: () {")
      (should (gethash "renamed" (jai-ts-mode-index-visible))))))

(ert-deftest jai-ts-mode-index-expired-module ()
  (jai-ts-mode-test-project
      '(("app.jai" . "Lib :: #import \"Stuff\";") ("modules/Stuff.jai" . "x :: 1;"))
    (let ((jai-ts-mode-index-typing t) (noninteractive nil))
      (should (gethash "x" (jai-ts-mode-index-visible "Lib")))
      (write-region "new_name :: 1;" nil "modules/Stuff.jai" nil 'silent)
      (setf (nth 1 (cdr (assoc "Lib" jai-ts-mode-index--snapshots))) 0)
      (should (gethash "new_name" (jai-ts-mode-index-visible "Lib"))))))

(ert-deftest jai-ts-mode-index-fast-scan-matches-treesit ()
  (let ((sig (lambda (e)
               (list (jai-ts-mode-entry-name e) (jai-ts-mode-entry-kind e)
                     (jai-ts-mode-entry-pos e) (jai-ts-mode-entry-scope e)
                     (jai-ts-mode-entry-spec e) (jai-ts-mode-entry-using e)))))
    ;; Standard constructs must stay on the fast path and match Tree-sitter exactly.
    (dolist (source
             (list
              "#scope_export\nFoo :: struct { x: int; }\nbar :: (a: int) -> int { return a; } @PrintLike\n"
              "#scope_module\nRATE : float64 : 1.0 / 60.0;\ncount: int = 3;\n#scope_file\n#import \"Basic\";\n"
              "using,only(a, b) Lib :: #import \"Stuff\";\nusing Lib;\n#if OS == .MACOS { mac :: 1; } else { other :: 2; }\n"
              "U :: union { a: int; b: float; }\nE :: enum u8 { A; B; }\nF :: #type () -> void;\n"
              "#module_parameters(FLAG := true);\n#assert(true);\n"
              "iNLINE :: (a: int) -> int { return a; }\nx :: iNLINE(1);\n"))
      (with-temp-buffer
        (insert source)
        (let* ((fast (jai-ts-mode-index--fast-scan "test.jai"))
               (parser (treesit-parser-create 'jai))
               (ts (jai-ts-mode-index--scan "test.jai" parser t)))
          (should-not (eq fast :fallback))
          (should (equal (mapcar sig fast) (mapcar sig ts))))))
    ;; Edge constructs must fall back cleanly instead of producing a mismatch.
    (dolist (source
             (list
              "s :: #string END\n}\nEND\nx :: 1;\n"
              "H :: struct (N: int) #modify { return true; } { a: [N] int; }\n"
              "explicit: ((x: int) -> int) : (x: int) -> int { return x; }\nalias :: explicit;\n"
              "A, B :: 1, 2;\n"
              "x :: () -> struct { f: int; } { y := 1; }\n"
              "x := () { y := 1; }\nz :: 2;\n"
              "x :: #type struct { a: int; }\ny :: 1;\n"
              "cb : (a: int) -> result: int;\n"
              "x :: inline (1 + 2);\n"
              "#if A == Foo.{}\n    #scope_file;\nB :: 1;\n"
              "#if A == .X\n  if B { C :: 1; }\n"))
      (with-temp-buffer
        (insert source)
        (should (eq :fallback (jai-ts-mode-index--fast-scan "test.jai")))))))

(provide 'jai-ts-mode-index-test)
;;; jai-ts-mode-index-test.el ends here
