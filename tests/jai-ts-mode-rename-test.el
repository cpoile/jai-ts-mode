;;; jai-ts-mode-rename-test.el --- Compiler rename integration -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-rename)

(defmacro jai-ts-mode-rename-test-project (files &rest body)
  (declare (indent 1))
  `(progn
     (skip-unless (executable-find "jai"))
     (jai-ts-mode-test-project ,files
       (let ((root (file-name-as-directory (file-truename root)))
             (jai-ts-mode-entry-file nil))
         ,@body))))

(ert-deftest jai-ts-mode-rename-overload ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "#load \"defs.jai\";\nmain :: () {\n a: s32 = 1; b: s64 = 2;\n pick(a); pick(b); // pick(b)\n s := \"pick\";\n}")
        ("defs.jai" . "pick :: (x: s32) {}\npick :: (x: s64) {}"))
    (goto-char 1) (search-forward "pick(" nil nil 2) (backward-char)
    (let ((questions 0)
          (user-emacs-directory root))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "select_wide"))
                ((symbol-function 'read-directory-name) (lambda (&rest _) root))
                ((symbol-function 'read-multiple-choice) (lambda (&rest _) (cl-incf questions) '(?y)))
                ((symbol-function 'jai-ts-mode-rename--preview) (lambda (&rest _) (ert-fail "Unexpected diff")))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
        (jai-ts-mode-rename t))
      (should (= questions 1)))
    (should (string-search "pick(a); select_wide(b); // pick(b)\n s := \"pick\";" (buffer-string)))
    (should (buffer-modified-p))
    (with-current-buffer (get-file-buffer (expand-file-name "defs.jai" root))
      (should (equal (buffer-string) "pick :: (x: s32) {}\nselect_wide :: (x: s64) {}"))
      (should (buffer-modified-p)))
    (dolist (s sources)
      (with-temp-buffer
        (insert-file-contents (expand-file-name (car s) root))
        (should (equal (buffer-string) (cdr s)))))))

(ert-deftest jai-ts-mode-rename-detect-project-and-entry ()
  (jai-ts-mode-test-project
      '(("src/lib/part.jai" . "run :: () {}")
        ("src/main.jai" . "") ("tests/main.jai" . "") ("shared.jai" . "")
        ("jails.json" . "{\"roots\":[\"src/main.jai\"]}"))
    (let ((default-directory temporary-file-directory)
          (jai-ts-mode-entry-file nil))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (_prompt dir)
                   (should (file-equal-p dir (expand-file-name "src/lib" root)))
                   (cons 'transient root)))
                ((symbol-function 'read-directory-name) (lambda (&rest _) (ert-fail "Root prompt")))
                ((symbol-function 'completing-read) (lambda (&rest _) (ert-fail "Entry prompt"))))
        (should (file-equal-p root (jai-ts-mode-rename--root nil)))
        (should (equal "src/main.jai" (jai-ts-mode-rename--entry root sources "src/lib/part.jai" nil)))
        (should (equal "tests/main.jai" (jai-ts-mode-rename--entry root sources "tests/main.jai" nil)))
        (cl-letf (((symbol-function 'json-parse-buffer) nil))
          (should (equal "src/main.jai" (jai-ts-mode-rename--entry root sources "shared.jai" nil))))
        (let ((jai-ts-mode-entry-file (expand-file-name "tests/main.jai" root)))
          (should (equal "tests/main.jai" (jai-ts-mode-rename--entry root sources "shared.jai" nil)))))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil)))
        (should (file-equal-p root (jai-ts-mode-rename--root nil)))))))

(ert-deftest jai-ts-mode-rename-prefix-root-selection ()
  (jai-ts-mode-test-project
      '(("src/part.jai" . "run :: () {}") ("src/main.jai" . "") ("tests/main.jai" . ""))
    (goto-char 1)
    (let ((default-directory temporary-file-directory)
          (jai-ts-mode-entry-file nil)
          (prompts nil))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                ((symbol-function 'read-string) (lambda (&rest _) "run_renamed"))
                ((symbol-function 'executable-find) (lambda (&rest _) "jai"))
                ((symbol-function 'read-directory-name) (lambda (&rest _) (push 'root prompts) root))
                ((symbol-function 'completing-read) (lambda (&rest _) (push 'entry prompts) "tests/main.jai"))
                ((symbol-function 'jai-ts-mode-rename--trust) (lambda (_) nil)))
        (jai-ts-mode-rename '(4))
        (should-not prompts)
        (jai-ts-mode-rename '(16))
        (should (equal prompts '(entry root)))))))

(ert-deftest jai-ts-mode-rename-ambiguous-entry ()
  (jai-ts-mode-test-project
      '(("shared.jai" . "") ("src/main.jai" . "") ("tests/main.jai" . "")
        ("jails.json" . "{\"roots\":[\"../outside.jai\"]}"))
    (let ((jai-ts-mode-entry-file nil))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "tests/main.jai")))
        (should (equal "tests/main.jai" (jai-ts-mode-rename--entry root sources "shared.jai" nil))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "../outside.jai")))
        (should-error (jai-ts-mode-rename--entry root sources "shared.jai" t) :type 'user-error)))))

(ert-deftest jai-ts-mode-rename-trust ()
  (let* ((user-emacs-directory (file-name-as-directory (make-temp-file "jai-trust-" t)))
         (root (expand-file-name "game/" user-emacs-directory))
         (store (locate-user-emacs-file "jai-rename-trusted-projects"))
         (answer ?n)
         (questions 0))
    (unwind-protect
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (prompt choices)
                     (cl-incf questions)
                     (should (equal prompt (format "Trust %s? (can execute #run code)" root)))
                     (assq answer choices))))
          (should-not (jai-ts-mode-rename--trust root))
          (setq answer ?y)
          (should (jai-ts-mode-rename--trust root))
          (should-not (file-exists-p store))
          (setq answer ?A)
          (should (jai-ts-mode-rename--trust root))
          (setq answer ?n)
          (should (jai-ts-mode-rename--trust root))
          (should (= questions 3))
          (setq root (expand-file-name "other/" root))
          (should-not (jai-ts-mode-rename--trust root))
          (should (= questions 4)))
      (delete-directory user-emacs-directory t))))

(ert-deftest jai-ts-mode-rename-fields-and-unsaved-edits ()
  (let ((coding-system-for-write 'utf-8-dos))
    (jai-ts-mode-rename-test-project
        '(("src/main.jai" . "#load \"defs.jai\";\nmain :: () {\n a: A; b: B;\n /* café 日 */ a.value = b.value;\n}\n")
          ("src/defs.jai" . "A :: struct { value: int; }\nB :: struct { value: int; }\n"))
      (goto-char 1) (search-forward "a.value")
      (let ((pos (- (point) 5)))
        (end-of-line) (insert " a.value += 1;")
        (pcase-let* ((snapshot (jai-ts-mode-rename--snapshot root))
                     (`(,edits ,proposed)
                      (jai-ts-mode-rename--plan snapshot "src/main.jai" "src/main.jai" pos "value" "amount")))
          (should (string-search "a.amount = b.value; a.amount += 1;" (cdr (assoc "src/main.jai" proposed))))
          (should (equal (cdr (assoc "src/defs.jai" proposed))
                         "A :: struct { amount: int; }\nB :: struct { value: int; }\n"))
          (goto-char (point-max)) (insert "// stale\n")
          (should-error (jai-ts-mode-rename--apply root snapshot edits proposed "amount") :type 'user-error)
          (should-not (string-search "amount" (buffer-string))))))))

(ert-deftest jai-ts-mode-rename-generic-shared-field ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "A :: struct { value: int; }\nB :: struct { value: int; }
get_value :: (v: $T) -> int { return v.value; }
main :: () { a: A; b: B; x := get_value(a); y := get_value(b); }"))
    (let ((err (should-error (jai-ts-mode-rename--plan sources "main.jai" "main.jai" 15 "value" "amount")
                             :type 'user-error)))
      (should (string-match-p "Ambiguous binding" (error-message-string err))))))

(ert-deftest jai-ts-mode-rename-uncovered-source ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "run :: () {}\nmain :: () { run(); }")
        ("other.jai" . "other :: () { run(); }"))
    (let ((err (should-error (jai-ts-mode-rename--plan sources "main.jai" "main.jai" 1 "run" "start")
                             :type 'user-error)))
      (should (string-match-p "Missing binding.*other.jai" (error-message-string err))))))

(ert-deftest jai-ts-mode-rename-parameter-and-rollback ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "#load \"defs.jai\";\nmain :: () { score(points = 4); }")
        ("defs.jai" . "score :: (points: int) -> int { return points; }"))
    (pcase-let* ((snapshot (jai-ts-mode-rename--snapshot root))
                 (`(,edits ,proposed)
                  (jai-ts-mode-rename--plan snapshot "main.jai" "defs.jai" 11 "points" "total")))
      (should (string-search "score(total = 4)" (cdr (assoc "main.jai" proposed))))
      (should (equal (cdr (assoc "defs.jai" proposed)) "score :: (total: int) -> int { return total; }"))
      (with-current-buffer (find-file-noselect (expand-file-name "defs.jai" root))
        (put-text-property 11 17 'read-only t))
      (should-error (jai-ts-mode-rename--apply root snapshot edits proposed "total") :type 'text-read-only)
      (should (equal snapshot (jai-ts-mode-rename--snapshot root)))
      (should-not (buffer-modified-p)))))

(ert-deftest jai-ts-mode-rename-collision ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "alpha :: 1;\nbeta :: 2;\nmain :: () { x := alpha + beta; }"))
    (should-error (jai-ts-mode-rename--plan sources "main.jai" "main.jai" 1 "alpha" "beta")
                  :type 'user-error)
    (should-not (buffer-modified-p))))

(ert-deftest jai-ts-mode-rename-silent-overload-capture ()
  ;; Both programs compile. Adding the s32 overload changes an untouched call.
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "alpha :: (x:s32) {} beta :: (x:s64) {} main :: () { a:s32; beta(a); }"))
    (let ((err (should-error (jai-ts-mode-rename--plan sources "main.jai" "main.jai" 1 "alpha" "beta")
                             :type 'user-error)))
      (should (string-match-p "changes the binding of beta" (error-message-string err))))))

(ert-deftest jai-ts-mode-rename-inactive-branch ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "foo :: () {} main :: () { foo(); #if false { foo(); } }"))
    (let ((err (should-error (jai-ts-mode-rename--plan sources "main.jai" "main.jai" 1 "foo" "bar")
                             :type 'user-error)))
      (should (string-match-p "Missing binding" (error-message-string err))))))

(ert-deftest jai-ts-mode-rename-module-type ()
  (jai-ts-mode-rename-test-project
      '(("src/main.jai" . "#import \"Model\"; main :: () { p: Point; }")
        ("src/modules/Model.jai" . "Point :: struct { x: int; } Line :: struct { p: Point; }"))
    (let ((proposed (cadr (jai-ts-mode-rename--plan
                           sources "src/main.jai" "src/modules/Model.jai" 1 "Point" "Pixel"))))
      (should (equal (cdar proposed) "#import \"Model\"; main :: () { p: Pixel; }"))
      (should (equal (cdadr proposed) "Pixel :: struct { x: int; } Line :: struct { p: Pixel; }")))))

(ert-deftest jai-ts-mode-rename-separate-locals ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "main :: () { score := 1; score += 1; } other :: () { score := 2; score += 3; }"))
    (let ((proposed (cadr (jai-ts-mode-rename--plan
                           sources "main.jai" "main.jai" 14 "score" "count"))))
      (should (equal (cdar proposed)
                     "main :: () { count := 1; count += 1; } other :: () { score := 2; score += 3; }")))))

(ert-deftest jai-ts-mode-rename-local-no-preview-by-default ()
  (jai-ts-mode-test-project '(("main.jai" . "main :: () { score := 1; score += 1; }"))
    (goto-char 1) (search-forward "score")
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "total"))
              ((symbol-function 'jai-ts-mode-rename--preview) (lambda (&rest _) (ert-fail "Unexpected diff")))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
      (jai-ts-mode-rename))
    (should (equal (buffer-string) "main :: () { total := 1; total += 1; }"))
    (should (buffer-modified-p))))

(ert-deftest jai-ts-mode-rename-local-without-compiler ()
  "Rename from a narrowed use. Keep member names, labels and other locals."
  (jai-ts-mode-test-project
      '(("main.jai" . "other :: () { score := 2; }\nmain :: () {\n score := 1; // score\n p.score = score;\n f(score = score, \"score\");\n score += 1;\n}"))
    (goto-char 1)
    (search-forward "p.score = score")
    (save-restriction
      (narrow-to-region (line-beginning-position) (line-end-position))
      (cl-letf ((jai-ts-mode-rename-preview t)
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional initial &rest _)
                   (should (equal initial "score"))
                   "total_points"))
                ((symbol-function 'executable-find) (lambda (&rest _) nil))
                ((symbol-function 'project-current) (lambda (&rest _) (ert-fail "Project lookup")))
                ((symbol-function 'jai-ts-mode-rename--snapshot) (lambda (_) (ert-fail "Project scan")))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _)
                   (should (string-search "    4 -  p.score = score;\n      +  p.score = total_points;"
                                          (buffer-string)))
                   t)))
        (jai-ts-mode-rename)))
    (should (equal (buffer-string)
                   "other :: () { score := 2; }\nmain :: () {\n total_points := 1; // score\n p.score = total_points;\n f(score = total_points, \"score\");\n total_points += 1;\n}"))))

(ert-deftest jai-ts-mode-rename-local-cancel-and-stale ()
  (jai-ts-mode-test-project
      '(("main.jai" . "main :: () { x := 2; x += 1; }"))
    (goto-char 1) (search-forward "x")
    (cl-letf ((jai-ts-mode-rename-preview t)
              ((symbol-function 'read-string) (lambda (&rest _) "next_value"))
              ((symbol-function 'jai-ts-mode-rename--project) (lambda (&rest _) (ert-fail "Unexpected build")))
              ((symbol-function 'jai-ts-mode-rename--preview) (lambda (&rest _) nil)))
      (jai-ts-mode-rename)
      (should-not (buffer-modified-p))
      (cl-letf (((symbol-function 'jai-ts-mode-rename--preview)
                 (lambda (&rest _) (save-excursion (goto-char (point-max)) (insert "// edited")) t)))
        (should-error (jai-ts-mode-rename) :type 'user-error))
      (should (equal (buffer-string) "main :: () { x := 2; x += 1; }// edited")))))

(ert-deftest jai-ts-mode-rename-local-fallback ()
  "Avoid guessing about external references, capture and special syntax."
  (dolist (src '("f :: (score: int) { print(score); }"
                 "score := 1; f :: () { score += 1; }"
                 "A :: struct { score: int; }"
                 "f :: () { score :: 1; }"
                 "f :: () { score := 1; total := 2; }"
                 "f :: () { score := 1; #if false { score += 1; } }"
                 "f :: (using p: P) { score := 1; }"
                 "f :: () { score := 1; helper :: () { score := 2; } }"
                 "f :: () { score := 1; while score := true { break score; } }"
                 "f :: () { score := 1; x := cast, /* modifier */ score(s32) score; }"
                 "f :: () { score := 1; x := xx, /* modifier */ score score; }"
                 "f :: () { score := 1; return, /* modifier */ score score; }"
                 "f :: () { score := 1; s :: #string,score END\nhello\nEND\n}"
                 "f :: () { score := 1; y := A.{score.x = 2}; }"
                 "f :: () { score := 1; score += 2;"))
    (jai-ts-mode-test-project (list (cons "main.jai" src))
      (goto-char 1) (search-forward "score")
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "total"))
                ((symbol-function 'jai-ts-mode-rename--project) (lambda (&rest _) 'project))
                ((symbol-function 'jai-ts-mode-rename--preview) (lambda (&rest _) (ert-fail src))))
        (should (eq 'project (jai-ts-mode-rename)))))))

(ert-deftest jai-ts-mode-rename-local-force-compiler ()
  (jai-ts-mode-test-project '(("main.jai" . "f :: () { score := 1; score += 1; }"))
    (goto-char 1) (search-forward "score")
    (let ((new "total"))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) new))
                ((symbol-function 'jai-ts-mode-rename--project) (lambda (&rest _) 'project))
                ((symbol-function 'jai-ts-mode-rename--preview) (lambda (&rest _) (ert-fail "Unexpected preview"))))
        (should (eq 'project (jai-ts-mode-rename t)))
        (dolist (name '("it" "int" "return"))
          (setq new name)
          (should (eq 'project (jai-ts-mode-rename))))))))

(ert-deftest jai-ts-mode-rename-undo-project ()
  (jai-ts-mode-rename-test-project
      '(("main.jai" . "#load \"defs.jai\";\nmain :: () { ping(); ping(); }")
        ("defs.jai" . "ping :: () {}"))
    (goto-char (point-max))
    (insert " // pre-existing edit")
    (let ((before (jai-ts-mode-rename--snapshot root))
          (jai-ts-mode-rename--last nil))
      (pcase-let ((`(,edits ,proposed)
                   (jai-ts-mode-rename--plan before "main.jai" "defs.jai" 1 "ping" "ping_remote")))
        (jai-ts-mode-rename--apply root before edits proposed "ping_remote"))
      (let ((defs (get-file-buffer (expand-file-name "defs.jai" root))))
        (should (buffer-modified-p defs))
        (with-current-buffer defs
          (save-restriction
            (narrow-to-region (1- (point-max)) (point-max))
            (cl-letf (((symbol-function 'jai-ts-mode-rename--analyze)
                       (lambda (&rest _) (ert-fail "Undo ran Jai"))))
              (jai-ts-mode-undo-rename))
            (should (buffer-narrowed-p))))
        (should (equal before (jai-ts-mode-rename--snapshot root)))
        (should (buffer-modified-p))
        (should-not (buffer-modified-p defs))
        (should-error (jai-ts-mode-undo-rename) :type 'user-error)))))

(ert-deftest jai-ts-mode-rename-undo-local-latest-only ()
  (jai-ts-mode-test-project
      '(("main.jai" . "// café\nmain :: () { score := 1; score += score; }"))
    (let ((jai-ts-mode-rename--last nil))
      (goto-char 1) (search-forward "score")
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "long_score")))
        (jai-ts-mode-rename))
      (let ((before (buffer-string)))
        (goto-char 1) (search-forward "long_score")
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "s")))
          (jai-ts-mode-rename))
        (should (string-search "s := 1; s += s;" (buffer-string)))
        (jai-ts-mode-undo-rename)
        (should (equal (buffer-string) before))
        (should (buffer-modified-p))
        (should-error (jai-ts-mode-undo-rename) :type 'user-error)))))

(ert-deftest jai-ts-mode-rename-undo-refuses-stale-or-rolls-back ()
  ;; main.jai is changed first. A text property on defs.jai forces
  ;; cancellation after the first buffer has already been edited.
  (dolist (change '(edit save reopen read-only property hook))
    (ert-info ((format "Intervening action: %s" change))
      (jai-ts-mode-test-project
          '(("main.jai" . "ping();") ("defs.jai" . "ping :: () {}"))
        (let* ((jai-ts-mode-rename--last nil)
               (defs (find-file-noselect (expand-file-name "defs.jai" root)))
               (before (jai-ts-mode-rename--snapshot root))
               (edits (make-hash-table :test #'equal))
               (after '(("defs.jai" . "pong :: () {}") ("main.jai" . "pong();"))))
          (dolist (source after)
            (puthash (car source) (list (make-jai-ts-mode-rename--token :pos 1 :name "ping")) edits))
          (jai-ts-mode-rename--apply root before edits after "pong")
          (with-current-buffer defs
            (pcase change
              ('edit (goto-char (point-max)) (insert " // more"))
              ('save (let ((make-backup-files nil) (require-final-newline nil)) (save-buffer)))
              ('reopen (let ((path buffer-file-name))
                         (set-buffer-modified-p nil)
                         (kill-buffer defs)
                         (setq defs (find-file-noselect path))))
              ('read-only (setq buffer-read-only t))
              ('property (with-silent-modifications (put-text-property 1 5 'read-only t)))
              ('hook (add-hook 'after-change-functions
                               (lambda (&rest _) (save-excursion (goto-char (point-max)) (insert "!")))
                               nil t))))
          (let ((prior (with-current-buffer defs (buffer-string))))
            (should-error (jai-ts-mode-undo-rename))
            (should (equal (buffer-string) "pong();"))
            (should (equal prior (with-current-buffer defs (buffer-string))))
            (should (buffer-modified-p))
            (when (eq change 'property)
              (with-current-buffer defs
                (let ((inhibit-read-only t))
                  (with-silent-modifications (remove-text-properties 1 5 '(read-only nil)))))
              (jai-ts-mode-undo-rename)
              (should (equal before (jai-ts-mode-rename--snapshot root))))))))))

(provide 'jai-ts-mode-rename-test)
;;; jai-ts-mode-rename-test.el ends here
