;;; jai-ts-mode-xref-test.el --- Jai module and source navigation -*- lexical-binding: t; -*-
(require 'ert)
(require 'jai-ts-mode)
(require 'jai-ts-mode-index)
(require 'xref)

(defun jai-ts-mode-test--lookup (text)
  (goto-char (point-min))
  (let ((case-fold-search nil)) (search-forward text))
  (backward-char)
  (let ((backend (xref-find-backend)))
    (should (eq backend 'jai-ts-mode))
    (mapcar #'xref-item-location
            (xref-backend-definitions backend (xref-backend-identifier-at-point backend)))))

(ert-deftest jai-ts-mode-xref-source-files ()
  (let* ((root (file-name-as-directory (make-temp-file "jai-xref" t)))
         (default-directory root)
         (jai-ts-mode-hook nil)
         (jai-ts-mode-jai-directory (expand-file-name "sdk" root))
         (jai-ts-mode-module-path nil)
         (jai-ts-mode-index--files (make-hash-table :test #'equal))
         (files '(("src/main.jai" . "#import \"Base\";
#import \"Tools\";
#load \"sub/first.jai\";
F :: #import,file \"sub/file.jai\";
D :: #import,dir \"sub/lib\";
sdl :: #import \"SDL3\";
main :: () {
    F.work(); D.work(); helper(); tool(); base();
    window: sdl.Window;
    sdl.poll_event();
    { sdl := get_object(); sdl.poll_event(); }
}")
                  ("modules/SDL3/module.jai" . "#load \"events.jai\";\n#load \"video.jai\";")
                  ("modules/SDL3/events.jai" . "// event API\n poll_event :: () {}")
                  ("modules/SDL3/video.jai" . "Window :: struct { id: int; }")
                  ("src/sub/first.jai" . "#load \"../main.jai\";\nhelper :: () {}")
                  ("src/sub/file.jai" . "work :: () {}")
                  ("src/sub/lib/module.jai" . "#load \"child.jai\";\nother :: () {}")
                  ("src/sub/lib/child.jai" . "work :: () { other(); }")
                  ("modules/Tools.jai" . "tool :: () {}")
                  ("sdk/modules/Tools.jai" . "tool :: () {}")
                  ("sdk/modules/Base/module.jai" . "#load \"base.jai\";")
                  ("sdk/modules/Base/base.jai" . "base :: () {}\nbase :: (x: int = 1) {}")))
         buffers)
    (unwind-protect
        (progn
          (pcase-dolist (`(,file . ,source) files)
            (make-directory (file-name-directory file) t)
            (write-region source nil file nil 'silent))
          (dolist (file '("src/sub/lib/child.jai" "src/main.jai"))
            (let ((buf (find-file-noselect (expand-file-name file root))))
              (push buf buffers)
              (with-current-buffer buf
                (delay-mode-hooks (jai-ts-mode)))))
          (save-window-excursion
            (pcase-dolist (`(,search ,path ,line ,column)
                           '(("#import \"Base" "sdk/modules/Base/module.jai" 1)
                             ("#import \"Tools" "modules/Tools.jai" 1)
                             ("#import \"SDL3" "modules/SDL3/module.jai" 1)
                             ("sub/first." "src/sub/first.jai" 1)
                             ("sub/file.jai" "src/sub/file.jai" 1)
                             ("sub/lib" "src/sub/lib/module.jai" 1)
                             ("F.work" "src/sub/file.jai" 1)
                             ("D.work" "src/sub/lib/child.jai" 1)
                             ("helper" "src/sub/first.jai" 2)
                             ("tool" "modules/Tools.jai" 1)
                             ("window: sdl" "modules/SDL3/module.jai" 1)
                             ("sdl.Window" "modules/SDL3/video.jai" 1)
                             ("sdl.poll_event" "modules/SDL3/events.jai" 2 1)))
              (ert-info ((format "Jump from %s to %s" search path))
                (switch-to-buffer (car buffers))
                (let ((target (expand-file-name path root)))
                  (should (equal (jai-ts-mode-test--lookup search)
                                 (list (xref-make-file-location target line (or column 0)))))
                  (xref-find-definitions (xref-backend-identifier-at-point (xref-find-backend)))
                  (should (equal buffer-file-name target))
                  (should (= (line-number-at-pos) line))
                  (should (= (current-column) (or column 0)))))))
          (with-current-buffer (car buffers)
            (should (equal '(1 2) (mapcar #'xref-location-line (jai-ts-mode-test--lookup "base")))))
          (with-current-buffer (car buffers)
            (goto-char (point-min))
            (search-forward "sdl.poll_event")
            (search-backward "poll_event")
            (save-restriction
              (narrow-to-region (point) (line-end-position))
              (should (equal (jai-ts-mode-test--lookup "poll_event")
                             (list (xref-make-file-location
                                    (expand-file-name "modules/SDL3/events.jai" root) 2 1)))))
            (goto-char (point-max))
            (search-backward "poll_event")
            (should-not (xref-backend-definitions (xref-find-backend) "poll_event"))
            (save-restriction
              (narrow-to-region (point) (line-end-position))
              (should-not (xref-backend-definitions (xref-find-backend) "poll_event"))))
          (with-current-buffer (cadr buffers)
            (should (equal (jai-ts-mode-test--lookup "other")
                           (list (xref-make-file-location
                                  (expand-file-name "src/sub/lib/module.jai" root) 2 0))))
            (goto-char (point-min))
            (insert "// unsaved\n"))
          (with-current-buffer (car buffers)
            (should (= 2 (xref-location-line (car (jai-ts-mode-test--lookup "D.work")))))))
      (dolist (file files)
        (when-let* ((buf (get-file-buffer (expand-file-name (car file) root))))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (delete-directory root t))))

(ert-deftest jai-ts-mode-xref-ignore-non-source-strings ()
  (with-temp-buffer
    (insert "#import,string \"inline\";\n#library \"external\";\n#import \"Basic\"(s = \"arg\");\n")
    (delay-mode-hooks (jai-ts-mode))
    (dolist (s '("inline" "external" "arg"))
      (goto-char (point-min))
      (search-forward s)
      (should-not (jai-ts-mode-source-directive (treesit-node-at (1- (point))))))))

(ert-deftest jai-ts-mode-xref-local-navigation ()
  (with-temp-buffer
    (insert "f :: (x: int) { print(x); }")
    (delay-mode-hooks (jai-ts-mode))
    (goto-char 23)
    (let ((backend (xref-find-backend)))
      (should (eq backend 'jai-ts-mode))
      (should (equal "x" (xref-backend-identifier-at-point backend)))
      (should (equal (mapcar #'xref-item-location (xref-backend-definitions backend "x"))
                     (list (xref-make-buffer-location (current-buffer) 7))))
      (goto-char 7)
      (should (equal (mapcar #'xref-item-location (xref-backend-references backend "x"))
                     (list (xref-make-buffer-location (current-buffer) 23))))
      (save-excursion (goto-char 23) (delete-char 1) (insert "y"))
      (should (jai-ts-mode-xref-local-p "x"))
      (should-not (xref-backend-references backend "x")))))

(ert-deftest jai-ts-mode-xref-opt-out-and-precedence ()
  (with-temp-buffer
    (insert "name :: 1;")
    (goto-char 1)
    (let ((jai-ts-mode-enable-xref nil))
      (delay-mode-hooks (jai-ts-mode))
      (should-not (memq #'jai-ts-mode-xref-backend xref-backend-functions)))
    (delay-mode-hooks (jai-ts-mode))
    (should (eq (xref-find-backend) 'jai-ts-mode))
    (add-hook 'xref-backend-functions (lambda () 'another-backend) nil t)
    (should (eq (xref-find-backend) 'another-backend))))

(ert-deftest jai-ts-mode-xref-module-path ()
  (let* ((root (make-temp-file "jai-path" t))
         (default-directory (file-name-as-directory root))
         (jai-ts-mode-jai-directory nil)
         (jai-ts-mode-module-path '("extra")))
    (unwind-protect
        (progn
          (dolist (dir '("extra" "modules"))
            (make-directory dir)
            (write-region "value :: 1;" nil (expand-file-name "Tools.jai" dir) nil 'silent))
          (should (equal (expand-file-name "extra/Tools.jai")
                         (jai-ts-mode-index-resolve '(module "Tools") default-directory))))
      (delete-directory root t))))

(ert-deftest jai-ts-mode-xref-identifier-boundaries ()
  (with-temp-buffer
    (insert "    name :: 42; // name")
    (delay-mode-hooks (jai-ts-mode))
    (goto-char 2)
    (should-not (jai-ts-mode-xref-backend))
    (search-forward "name")
    (should (equal (xref-backend-identifier-at-point (xref-find-backend)) "name"))
    (search-forward "// na")
    (should-not (jai-ts-mode-xref-backend))))

(ert-deftest jai-ts-mode-xref-detect-installation ()
  (let* ((root (file-name-as-directory (make-temp-file "jai-sdk" t)))
         (default-directory root))
    (unwind-protect
        (progn
          (make-directory "bin")
          (make-directory "modules")
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (cmd) (and (equal cmd "jai-linux")
                                        (expand-file-name "bin/jai-linux")))))
            (should (file-equal-p root (jai-ts-mode-index--detect-directory)))))
      (delete-directory root t))))

(defun jai-ts-mode-test--binding-groups (source word groups)
  "Check every occurrence of WORD against the expected binding GROUPS.
Each group lists the occurrence numbers of one declaration and its uses.
Occurrences omitted from all groups must not resolve to a local."
  (with-temp-buffer
    (insert source)
    (delay-mode-hooks (jai-ts-mode))
    (should-not (treesit-node-check (treesit-buffer-root-node) 'has-error))
    (let ((case-fold-search nil) positions)
      (goto-char (point-min))
      (while (re-search-forward (concat "\\_<" (regexp-quote word) "\\_>") nil t)
        (push (match-beginning 0) positions))
      (setq positions (nreverse positions))
      (dolist (group groups)
        (let ((expected (mapcar (lambda (n) (or (nth (1- n) positions)
                                                (ert-fail (list "Missing occurrence" n))))
                                group)))
          (dolist (pos expected)
            ;; Check the start, last character and position just after the name.
            (dolist (offset (list 0 (1- (length word)) (length word)))
              (goto-char (+ pos offset))
              (ert-info ((format "%s, position %s, group %s" source (point) group))
                (let ((backend (xref-find-backend)))
                  (should (eq backend 'jai-ts-mode))
                  (should (equal word (xref-backend-identifier-at-point backend)))
                  (should (equal (mapcar #'xref-item-location
                                         (xref-backend-definitions backend word))
                                 (list (xref-make-buffer-location (current-buffer) (car expected)))))
                  (should (equal (mapcar #'xref-item-location
                                         (xref-backend-references backend word))
                                 (mapcar (lambda (p) (xref-make-buffer-location (current-buffer) p))
                                         (cdr expected))))))))))
      (cl-loop for pos in positions for n from 1
               unless (seq-some (lambda (group) (memq n group)) groups)
               do (goto-char pos)
               (should-not (jai-ts-mode-xref-local-p word))))))

(ert-deftest jai-ts-mode-xref-shadowed-initializers-and-loop-bodies ()
  (jai-ts-mode-test--binding-groups
   "f :: (val: int) { { val := val; log(val); } for val: val log(val); log(val); }"
   "val" '((1 3 6 8) (2 4) (5 7))))

(ert-deftest jai-ts-mode-xref-excludes-labels-members-and-text ()
  (jai-ts-mode-test--binding-groups
   "f :: (arg: int) { call(arg = arg); p.arg = arg; log(.arg, \"arg\"); /* arg */ }"
   "arg" '((1 3 5))))

(ert-deftest jai-ts-mode-xref-nested-signatures ()
  (jai-ts-mode-test--binding-groups
   "f :: (num: int, cb: (num: int) -> int) { g := (num: int) -> int { return num; }; cb(num); }"
   "num" '((1 5) (3 4))))

(ert-deftest jai-ts-mode-xref-nested-procedures ()
  (jai-ts-mode-test--binding-groups
   "f :: () { helper :: (n: int) { if n > 0 helper(n-1); } helper(2); }"
   "helper" '((1 2 3))))

(ert-deftest jai-ts-mode-xref-nested-procedure-parameter-shadow ()
  (jai-ts-mode-test--binding-groups
   "f :: () { helper :: (helper: int) { use(helper); } helper(2); }"
   "helper" '((1 4) (2 3))))

(ert-deftest jai-ts-mode-xref-utf8-and-case ()
  (jai-ts-mode-test--binding-groups
   "f :: (π_value: int, π_Value: int) { log(\"😀\", π_Value, π_value); }"
   "π_value" '((1 2))))

(ert-deftest jai-ts-mode-xref-comment-within-import ()
  (with-temp-buffer
    (insert "#import /* example */ \"Basic\";")
    (delay-mode-hooks (jai-ts-mode))
    (goto-char (point-min))
    (search-forward "exam")
    (should-not (jai-ts-mode-xref-backend))
    (search-forward "Bas")
    (should (equal (xref-backend-identifier-at-point (xref-find-backend)) "Basic"))))

(ert-deftest jai-ts-mode-xref-narrowed-scope ()
  "A visible use can have a declaration and other uses outside the restriction."
  (with-temp-buffer
    (insert "f :: (total: int) {\n    use(total);\n    use(total);\n}\n")
    (delay-mode-hooks (jai-ts-mode))
    (goto-char 1)
    (search-forward "total")
    (let* ((decl (match-beginning 0))
           (uses (cl-loop while (search-forward "total" nil t) collect (match-beginning 0))))
      (goto-char (car uses))
      (narrow-to-region (line-beginning-position) (line-end-position))
      (let ((bounds (cons (point-min) (point-max))))
        (dotimes (_ 2)
          (should (equal (mapcar #'xref-item-location
                                 (xref-backend-definitions (xref-find-backend) "total"))
                         (list (xref-make-buffer-location (current-buffer) decl))))
          (should (equal (mapcar #'xref-item-location
                                 (xref-backend-references (xref-find-backend) "total"))
                         (mapcar (lambda (pos) (xref-make-buffer-location (current-buffer) pos))
                                 uses)))
          (should (= (point) (car uses)))
          (should (equal bounds (cons (point-min) (point-max)))))))))

(ert-deftest jai-ts-mode-xref-block-types-and-siblings ()
  (dolist (kind '("struct { x: int; }" "enum { A; B; }"))
    (jai-ts-mode-test--binding-groups
     (format "T :: struct {} f :: () { T :: %s t: T; }" kind)
     "T" '((2 3))))
  (jai-ts-mode-test--binding-groups
   "f :: () { h :: () {} g :: () { h(); } h(); }" "h" '((1 2 3)))
  (jai-ts-mode-test--binding-groups
   "f :: () { h :: () { h :: () { h(); } h(); } h(); }" "h" '((1 5) (2 3 4))))

(ert-deftest jai-ts-mode-xref-implicit-iterators-mask-outer-names ()
  (dolist (name '("it" "it_index"))
    (jai-ts-mode-test--binding-groups
     (format "f :: () { %s := 1; for xs { use(%s); } use(%s); }" name name name)
     name '((1 3)))))

(ert-deftest jai-ts-mode-xref-runtime-and-compile-time-boundaries ()
  (jai-ts-mode-test--binding-groups
   "f :: () { x := 1; S :: struct { x :: 2; y :: x; } use(x); }" "x" '((1 4)))
  (dolist (word '("T" "N"))
    (jai-ts-mode-test--binding-groups
     "f :: (x: $T, $N: int) { g :: () { y: T; z := N; } g(); }" word '((1 2))))
  (jai-ts-mode-test--binding-groups
   "f :: () { it_index := 1; for 0..3 { use(it_index); } for v /*c*/: xs use(it_index); }"
   "it_index" '((1 2))))

(provide 'jai-ts-mode-xref-test)
;;; jai-ts-mode-xref-test.el ends here
