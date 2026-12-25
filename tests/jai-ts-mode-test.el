;;; jai-ts-mode-test.el --- Jai parser and editor integration tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'package)
(require 'jit-lock)
(require 'seq)
(require 'jai-ts-mode)

(defvar jit-lock-start)
(defvar jit-lock-end)

(defun jai-ts-mode-tests--check-faces (pairs)
  "Check that the buffer parses and each token in PAIRS has its expected face."
  (unless (treesit-language-available-p 'jai)
    (ert-skip "jai parser not available"))
  (jai-ts-mode)
  (font-lock-ensure)
  (should-not (treesit-node-check (treesit-buffer-root-node) 'has-error))
  (goto-char (point-min))
  (dolist (pair pairs)
    (search-forward (car pair))
    (should (eq (get-text-property (1- (point)) 'face) (cdr pair)))))

(defun jai-ts-mode-tests--fresh-emacs (form)
  "Run FORM before the test suite's dependencies have been loaded."
  (with-temp-buffer
    (unless (eq 0 (call-process (expand-file-name invocation-name invocation-directory)
                                nil t nil "-Q" "--batch" "-L" "." "--eval"
                                (prin1-to-string form)))
      (ert-fail (buffer-string)))))

(ert-deftest jai-ts-mode-deferred-compilation ()
  (let ((default-directory (file-name-directory (locate-library "jai-ts-mode.el"))))
    (jai-ts-mode-tests--fresh-emacs
     '(progn
        (require 'jai-ts-mode)
        (when (featurep 'compile) (error "Loaded compile eagerly"))
        (require 'compile)
        (unless (and (memq 'jai compilation-error-regexp-alist)
                     (equal (cadr (assq 'jai compilation-error-regexp-alist-alist))
                            jai-ts-mode-error-regexp))
          (error "Missing Jai compilation matcher"))))))

(ert-deftest jai-ts-mode-package-autoloads ()
  (let ((dir (make-temp-file "jai-autoloads" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir)))
          (copy-file (locate-library "jai-ts-mode.el") "jai-ts-mode.el")
          (package-generate-autoloads "jai-ts-mode" default-directory)
          (jai-ts-mode-tests--fresh-emacs
           '(progn
              (load "jai-ts-mode-autoloads")
              (unless (and (autoloadp (symbol-function 'jai-ts-mode))
                           (featurep 'treesit))
                (error "Jai autoloads failed to initialize")))))
      (delete-directory dir t))))

(ert-deftest jai-ts-mode-declaration-names ()
  (with-temp-buffer
    (insert "S :: struct { a, b: int; }\nE :: enum { A; B :: A; }\n"
            "K :: other;\nf :: (x: $T, y: int = K) -> (r: int) { "
            "d, e := g(x); d = y; for v, i: items { g(i); } "
            "g(x = x); return d; }")
    (jai-ts-mode)
    (let ((root (treesit-buffer-root-node)))
      (should-not (treesit-node-check root 'has-error))
      (should (equal (mapcar (lambda (n) (treesit-node-text n t))
                             (seq-filter #'jai-ts-mode-declaration-name-p
                                         (treesit-query-capture root '((identifier) @id) nil nil t)))
                     '("S" "a" "b" "E" "A" "B" "K" "f" "x" "T" "y" "r" "d" "e" "v" "i"))))))

(ert-deftest jai-ts-mode-local-polymorphic-type ()
  (with-temp-buffer
    (insert "f :: (x: $T, y: T) -> T { z: T = x; v: Lib.T; return z; }")
    (jai-ts-mode)
    (search-backward "$T")
    (should (equal "T" (save-excursion (forward-char) (thing-at-point 'symbol t))))
    (should (= 4 (length (jai-ts-mode-local-occurrences (treesit-node-at (1+ (point)))))))))

(ert-deftest jai-ts-mode-local-shadowing ()
  (with-temp-buffer
    (insert "f :: (x: int) -> (y: int) { y = x; { x := x; log(x); } "
            "for x: x log(x); log(x = x, a.x); return y; }")
    (jai-ts-mode)
    (should-not (treesit-node-check (treesit-buffer-root-node) 'has-error))
    (dolist (group '((7 33 43 63 81) (19 29 97) (38 50) (60 69)))
      (dolist (pos group)
        (should (equal group (mapcar #'treesit-node-start
                                    (jai-ts-mode-local-occurrences (treesit-node-at pos)))))))
    (dolist (pos '(1 77 86))
      (should-not (jai-ts-mode-local-occurrences (treesit-node-at pos))))))

(ert-deftest jai-ts-mode-navigation-at-end-of-buffer ()
  (skip-unless (treesit-language-available-p 'jai))
  (dolist (suffix '("" "\n"))
    (with-temp-buffer
      (insert "first :: () {\n    return;\n}\nsecond :: () {\n    return;\n}" suffix)
      (jai-ts-mode)
      (goto-char (point-max))
      (jai-ts-mode-previous-definition)
      (should (looking-at "second"))
      (jai-ts-mode-previous-definition)
      (should (looking-at "first")))))

(ert-deftest jai-ts-mode-navigation-in-empty-buffer ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (jai-ts-mode)
    (jai-ts-mode-previous-definition)
    (jai-ts-mode-next-definition)
    (should (= (point) (point-min)))))

(ert-deftest jai-ts-mode-navigation-adjacent-definitions ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "f :: () {}\ng :: () {}\nh :: () {}\n")
    (jai-ts-mode)
    (goto-char (point-min))
    (jai-ts-mode-next-definition)
    (should (looking-at "g ::"))
    (jai-ts-mode-next-definition)
    (should (looking-at "h ::"))
    (jai-ts-mode-previous-definition 2)
    (should (looking-at "f ::"))))

(ert-deftest jai-ts-mode-navigation-after-inline-directive ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "first :: () {}\n"
            "#if OS == .WINDOWS  counter :: () -> u64 #expand { return 0; }\n"
            "// CPU time\n"
            "#if BENCHMARKING  seconds :: () -> float64 { return 0; }\n"
            "last :: () {}\n")
    (jai-ts-mode)
    (goto-char (point-min))
    (jai-ts-mode-next-definition 1)
    (should (looking-at-p "counter ::"))
    (let ((start (point)))
      (jai-ts-mode-next-definition 1)
      (should (looking-at-p "seconds ::"))
      (jai-ts-mode-next-definition 1)
      (should (looking-at-p "last ::"))
      (jai-ts-mode-previous-definition 1)
      (should (looking-at-p "seconds ::"))
      (jai-ts-mode-previous-definition 1)
      (should (= (point) start))
      (jai-ts-mode-next-definition 2)
      (should (looking-at-p "last ::"))
      (jai-ts-mode-previous-definition 2)
      (should (= (point) start))
      (beginning-of-line)
      (jai-ts-mode-next-definition 1)
      (should (looking-at-p "seconds ::")))))

(ert-deftest jai-ts-mode-navigation-indented-name ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "first :: () {}\n#if WINDOWS {\n    counter :: () {}\n}\nlast :: () {}\n")
    (jai-ts-mode)
    (goto-char (point-min))
    (jai-ts-mode-next-definition 1)
    (should (looking-at-p "counter ::"))
    (jai-ts-mode-next-definition 1)
    (should (looking-at-p "last ::"))
    (jai-ts-mode-previous-definition 1)
    (should (looking-at-p "counter ::"))))

(ert-deftest jai-ts-mode-delimiter-movement ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "f :: () { x := foo(a, bar(b)); y := arr[i+1]; z := Point.{ x = 1 }; }")
    (jai-ts-mode)
    (goto-char (point-min))
    (while (re-search-forward "[[({]" nil t)
      (let* ((start (1- (point)))
             (end (scan-sexps start 1)))
        (save-excursion
          (goto-char start)
          (forward-sexp)
          (should (= (point) end))
          (backward-sexp)
          (should (= (point) start)))))))

(ert-deftest jai-ts-mode-punctuation-query-compiles ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "main :: () {\n    value := 1;\n}\n")
    (jai-ts-mode)
    (let ((rule (seq-find (lambda (rule) (eq (nth 2 rule) 'punctuation))
                          jai-ts-mode--font-lock-rules)))
      (should rule)
      (should (treesit-query-capture (treesit-buffer-root-node 'jai) (car rule))))
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "{")
    (should (eq (get-text-property (1- (point)) 'face)
                'font-lock-punctuation-face))))

(ert-deftest jai-ts-mode-enum-member-faces ()
  (with-temp-buffer
    (insert "Color :: enum { RED :: 1; BLUE; GREEN :: 3; }\n"
            "Flags :: enum_flags u32 { Read; Write :: Read; }\n"
            "main :: () { BLUE; }\n")
    (jai-ts-mode-tests--check-faces
     '(("RED" . font-lock-type-face)
       ("1" . font-lock-number-face)
       ("BLUE" . font-lock-type-face)
       ("GREEN" . font-lock-type-face)
       ("Read" . font-lock-type-face)
       ("Write" . font-lock-type-face)))
    ;; Neither an initializer nor an ordinary statement declares a member.
    (dolist (name '("Read" "BLUE"))
      (search-forward name)
      (should-not (eq (get-text-property (1- (point)) 'face) 'font-lock-type-face)))))

(ert-deftest jai-ts-mode-literal-and-macro-faces ()
  (with-temp-buffer
    (insert "f :: (cs := #scope_caller) #expand {
    data = { items = [register(x), register(y)] };
    push_context,defer_pop(cs) remap_context();
    defer,scope(cs) cleanup();
    if done return,invoker;
    return,macro_constant cs;
}")
    (jai-ts-mode-tests--check-faces
     '(("#scope_caller" . font-lock-preprocessor-face)
       ("[" . font-lock-punctuation-face)
       ("register" . font-lock-function-call-face)
       ("register" . font-lock-function-call-face)
       ("defer_pop" . font-lock-keyword-face)
       ("remap_context" . font-lock-function-call-face)
       ("scope" . font-lock-keyword-face)
       ("cleanup" . font-lock-function-call-face)
       ("invoker" . font-lock-keyword-face)
       ("macro_constant" . font-lock-keyword-face)))))

(ert-deftest jai-ts-mode-declaration-faces ()
  (with-temp-buffer
    (insert "V :: struct { x: float; #overlay (x) using xy: Vector2; }
f :: (x: $T/.[string, u8],) { push_context { y := cast(u8, x); } }
s :: #string,\\% END
hello
END
;")
    (jai-ts-mode-tests--check-faces
     '(("#overlay" . font-lock-preprocessor-face)
       ("using" . font-lock-keyword-face)
       ("push_context" . font-lock-keyword-face)
       ("cast" . font-lock-keyword-face)
       ("hello" . font-lock-string-face)))))

(ert-deftest jai-ts-mode-loop-and-callback-faces ()
  (with-temp-buffer
    (insert "#scope_module
f :: () {
    x := ifx ok { 1; } else { 2; }
    for *=pointer, <=reverse a visit(it);
    sort(a, (value: u64) -> u64 { return value; });
}")
    (jai-ts-mode-tests--check-faces
     '(("#scope_module" . font-lock-preprocessor-face)
       ("ifx" . font-lock-keyword-face)
       ("*=" . font-lock-operator-face)
       ("<=" . font-lock-operator-face)
       ("visit" . font-lock-function-call-face)
       ("sort" . font-lock-function-call-face)
       ("return" . font-lock-keyword-face)))))

(ert-deftest jai-ts-mode-using-faces ()
  (with-temp-buffer
    (insert "S :: struct { using,only(w) q: Quaternion; }
f :: (using,except(x,y) q: Quaternion) {
    if String.contains(old, \"revenue\") { skip(); }
    using,map(rename) procs;
}")
    (jai-ts-mode-tests--check-faces
     '(("using" . font-lock-keyword-face)
       ("only" . font-lock-keyword-face)
       ("using" . font-lock-keyword-face)
       ("except" . font-lock-keyword-face)
       ("contains" . font-lock-function-call-face)
       ("map" . font-lock-keyword-face)))))

(ert-deftest jai-ts-mode-structural-editing ()
  (with-temp-buffer
    (insert "work :: (x: int) -> bool {
config = {
field = register(x),
};
#if false { disabled(); } else { active(); }
return true;
}
")
    (jai-ts-mode-tests--check-faces
     '(("work" . font-lock-function-name-face)
       ("register" . font-lock-function-call-face)
       ("disabled" . font-lock-comment-face)
       ("active" . font-lock-function-call-face)))
    (let ((proc (treesit-node-child (treesit-buffer-root-node) 0)))
      (should (equal (jai-ts-mode--proc-signature proc) "work :: (x: int) -> bool")))
    (let ((jai-ts-mode-indent-offset 4))
      (indent-region (point-min) (point-max)))
    (goto-char (point-min))
    (should (search-forward "\n    config = {\n        field = register(x),\n    };" nil t))
    (search-backward "register")
    (let* ((name (treesit-node-at (point)))
           (call (treesit-node-parent name)))
      (should (equal (treesit-node-type call) "call_expression"))
      (should (treesit-node-eq name (treesit-node-child-by-field-name call "function")))
      (should (equal (treesit-node-type (treesit-node-parent call)) "field_initializer")))
    (jai-ts-mode-previous-definition)
    (should (= (point) (point-min)))))

(ert-deftest jai-ts-mode-incremental-here-string ()
  (with-temp-buffer
    (insert "data :: #string END\nnot END yet\nEND\nnext :: () { visit(); }")
    (jai-ts-mode-tests--check-faces
     '(("not END" . font-lock-string-face)
       ("next" . font-lock-function-name-face)
       ("visit" . font-lock-function-call-face)))
    (goto-char (point-min))
    (search-forward "not END yet")
    (insert "\nENDING\n/* unmatched inside string")
    (font-lock-ensure)
    (should-not (treesit-node-check (treesit-buffer-root-node) 'has-error))
    (should (eq (get-text-property (1- (point)) 'face) 'font-lock-string-face))
    (search-forward "visit")
    (should (eq (get-text-property (1- (point)) 'face) 'font-lock-function-call-face))))

(ert-deftest jai-ts-mode-structural-ast-and-operators ()
  (with-temp-buffer
    (insert "PFN :: #type () -> void;
operator ! :: inline (a: Foo.Bar) -> bool {
    x := a + b * 2;
    y: int = ---;
    for i: 0..10 {
        visit(i);
    }
    return x == 0;
}
")
    (jai-ts-mode-tests--check-faces
     '(("#type" . font-lock-preprocessor-face)
       ("operator !" . font-lock-function-name-face)
       ("Bar" . font-lock-type-face)
       ("---" . font-lock-constant-face)
       ("visit" . font-lock-function-call-face)))
    (goto-char (point-min))
    (search-forward "b * 2")
    (let* ((two (treesit-node-at (1- (point))))
           (mul (treesit-node-parent two))
           (add (treesit-node-parent mul)))
      (should (equal (treesit-node-type mul) "binary_expression"))
      (should (equal (treesit-node-type add) "binary_expression"))
      (should (equal (treesit-node-text mul t) "b * 2"))
      (should (equal (treesit-node-text add t) "a + b * 2")))
    (search-forward "0..10")
    (let ((range (treesit-node-parent (treesit-node-at (1- (point))))))
      (should (equal (treesit-node-type range) "range_expression")))))

(ert-deftest jai-ts-mode-structural-navigation ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "Data :: struct { value: int; }
f :: (n: int, m: int) -> int {
    x := n + 1;
    return x;
}
")
    (jai-ts-mode)
    (goto-char (point-min))
    (search-forward "return x;")
    (beginning-of-defun)
    (should (looking-at "f ::"))
    (beginning-of-defun)
    (should (looking-at "Data ::"))
    (when (boundp 'treesit-thing-settings)
      (goto-char (point-min))
      (search-forward "x := n + 1;")
      (beginning-of-line)
      (skip-chars-forward " ")
      (treesit-end-of-thing 'sentence)
      (should (eq (char-before) ?\;))
      (treesit-beginning-of-thing 'sentence)
      (should (looking-at "x := n \\+ 1;"))
      (goto-char (point-min))
      (search-forward "(")
      (backward-char)
      (treesit-end-of-thing (if (= emacs-major-version 30) 'jai-list 'list))
      (should (eq (char-before) ?\))))))

(ert-deftest jai-ts-mode-standalone-else-indentation ()
  (skip-unless (treesit-language-available-p 'jai))
  (let ((expected "f :: () {
    if foo log(\"foo\");
    else log(\"bar\");
    if foo
        log(\"foo\");
    else
        log(\"bar\");
    if foo {
        log(\"foo\");
    }
    else {
        log(\"bar\");
    }
}
"))
    (with-temp-buffer
      (insert (replace-regexp-in-string "^ +" "" expected))
      (jai-ts-mode)
      (let ((jai-ts-mode-indent-offset 4))
        (indent-region (point-min) (point-max)))
      (should (equal (buffer-string) expected)))))

(ert-deftest jai-ts-mode-if-case-indentation ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "f :: () {\nif soda.flavor == {\ncase .BANANA;\nprint(\"hi\\n\");\n#through;\ncase .APPLE;\nprint(\"bye\\n\");\n}\n#if OS == {\ncase .MACOS;\ninit_macos();\n}\n}\n")
    (jai-ts-mode)
    (let ((jai-ts-mode-indent-offset 4))
      (indent-region (point-min) (point-max)))
    (should (equal (buffer-string)
                   "f :: () {\n    if soda.flavor == {\n        case .BANANA;\n            print(\"hi\\n\");\n            #through;\n        case .APPLE;\n            print(\"bye\\n\");\n    }\n    #if OS == {\n        case .MACOS;\n            init_macos();\n    }\n}\n"))))

(ert-deftest jai-ts-mode-matching-brace-and-align-struct ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "S :: struct {\n    a: int;\n    longer_name: float;\n}\n")
    (jai-ts-mode)
    (goto-char (point-min))
    (search-forward "{")
    (backward-char)
    (jai-ts-mode--matching-brace)
    (should (eq (char-before) ?\}))
    (goto-char (point-min))
    (search-forward "a: int")
    (jai-ts-mode--align-struct)
    (should (equal (buffer-string)
                   "S :: struct {\n    a:           int;\n    longer_name: float;\n}\n"))))

(ert-deftest jai-ts-mode-static-if-literal-conditions ()
  (with-temp-buffer
    (insert "#if 0 { helper :: () { print(\"off\"); } }
#if DEBUG == 0 { release(); } else { trace(); }
f :: () { if 0 { ordinary(); } }")
    (jai-ts-mode-tests--check-faces
     '(("0" . font-lock-number-face)
       ("{" . font-lock-comment-face)
       ("helper" . font-lock-comment-face)
       ("off" . font-lock-comment-face)
       ("} }" . font-lock-comment-face)
       ("release" . font-lock-function-call-face)
       ("trace" . font-lock-function-call-face)
       ("ordinary" . font-lock-function-call-face)))))

(ert-deftest jai-ts-mode-static-if-toggle ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "#if 0\n{ yes(); } else { no(); }")
    (jai-ts-mode)
    (dolist (case '(("0" nil) ("1" t) ("1 == 0" nil) ("(0x10 == 1_6)" t)
                    ("0b11 /* three */ < 0o2" nil) ("true" t) ("false" nil)))
      (goto-char (point-min))
      (search-forward "#if ")
      (delete-region (point) (line-end-position))
      (insert (car case))
      (font-lock-ensure)
      (search-forward "yes")
      (should (eq (get-text-property (1- (point)) 'face)
                  (if (cadr case) 'font-lock-function-call-face 'font-lock-comment-face)))
      (search-forward "no")
      (should (eq (get-text-property (1- (point)) 'face)
                  (if (cadr case) 'font-lock-comment-face 'font-lock-function-call-face))))))

(ert-deftest jai-ts-mode-static-if-refontify-region ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "f :: () {\n    #if false {\n        disabled();\n    } else {\n        active();\n    }\n}\n")
    (jai-ts-mode)
    (goto-char (point-min))
    (search-forward "false")
    (let ((jit-lock-start (match-beginning 0))
          (jit-lock-end (match-end 0)))
      (jai-ts-mode--extend-font-lock-region-for-static-if jit-lock-start jit-lock-end 0)
      (goto-char (point-min))
      (search-forward "#if")
      (should (<= jit-lock-start (match-beginning 0)))
      (search-forward "active();")
      (should (>= jit-lock-end (point))))))

(ert-deftest jai-ts-mode-local-syntax-error ()
  (skip-unless (treesit-language-available-p 'jai))
  (with-temp-buffer
    (insert "bad := + ;\nok :: 1;\n")
    (jai-ts-mode)
    (font-lock-ensure)
    (let ((root (treesit-buffer-root-node)))
      (should (treesit-node-check root 'has-error))
      (let ((last (treesit-node-child root (1- (treesit-node-child-count root)))))
        (should (equal (treesit-node-type last) "const_declaration"))
        (should-not (treesit-node-check last 'has-error))))))

(provide 'jai-ts-mode-test)
;;; jai-ts-mode-test.el ends here
