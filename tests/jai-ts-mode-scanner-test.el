;;; jai-ts-mode-scanner-test.el --- Disk scanner differential tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-test--scan-simple
  '("f :: () { // {\n }\nforgotten :: 1;\ng :: () { // }\n }"
    "f :: () { // }\n local :: 1; // {\n }\nfound :: 1;"
    "f :: () { /* \" { /* nested */ */ }\nfound :: 1;\ng :: () { /* } */ }"
    "f :: (a: int /* ) */) { print(\"}\\\"\"); }\nfound :: 1;"
    "// αβ\n#scope_module\nusing,except(x, y) Lib :: #import,file \"l.jai\";"
    "#if FLAG { #scope_file; x :: 1; } else { y :: 2; } z :: 3;"
    "foo :: (a: int) -> int #foreign \"foo\"; foo :: () {}"
    "foo :: (/* before */ a /* after */ : int) {} // trailing comment"
    "foo :: (/* empty */) {} /* trailing comment */"
    "#import,string \"ignored\";"
    "")
  "Inputs that should stay on the fast path.")

(defconst jai-ts-mode-test--scan-ambiguous
  '("Foo :: struct { a: int; }\nfoo :: () -> value: Foo = .{} { local :: 42; }\ny :: 1;"
    "Foo :: 1; using "
    "Foo :: 1; using,only(a, b) /* EOF */"
    "Foo :: 1\nB :: 2;"
    "Foo :: 1\n#scope_file;\nhidden :: 2;"
    "foo := 1\n#scope_module;\nhidden :: 2;"
    "#if FLAG push_context ctx { x :: 1; }"
    "x :, y := a();"
    "x :: 1; f :: () {"
    "x :: 1; /* outer /* inner */ y :: 2;"
    "x :: 1; /* #scope_file; y :: 2;"
    "x :: 1; \u00a0y :: 2;"
    "x\u2003 :: 1;"
    "break :: 1;"
    "using xx;"
    "using foo :: (a: int) { hidden :: 2; }"
    "f :: (a: ) { found :: 1; }"
    "f :: (a: int, .. X) { found :: 1; }"
    "#if xx { found :: 2; }"
    "flag :: (a == b) { found :: 2; }"
    "flag :: (a /* : */) { found :: 2; }"
    "f :: () { a :: #stringα\n } hidden :: 2; y :: () {\nα\n; }"
    "x :: 1; #if FLAG { y :: 2;"
    "x :: 1; #import \"unterminated"
    "x :: 1; #load \"missing.jai\""
    "f :: () { ifx flag { x = 1; } else { x = 2; } }"
    "T :: struct { a: int; @note({) }\n#scope_file\nZ :: struct { a: int; @note(}) }\nsecret :: 1;"
    "T :: struct { value: string; @\"name\" }")
  "Inputs that require a whole-file fallback, including any earlier entries.")

(ert-deftest jai-ts-mode-scanner-records ()
  (dolist (ignore '(nil t))
    (dolist (source (append jai-ts-mode-test--scan-simple jai-ts-mode-test--scan-ambiguous))
      (ert-info ((format "parse-sexp-ignore-comments=%S, source=%S" ignore source))
        (with-temp-buffer
          (insert source)
          (setq-local parse-sexp-ignore-comments ignore)
          (let ((fast (jai-ts-mode-index--fast-scan "test.jai")))
            (if (member source jai-ts-mode-test--scan-ambiguous)
                (should (eq :fallback fast))
              (should (equal fast (jai-ts-mode-index--scan
                                   "test.jai" (treesit-parser-create 'jai) t))))
            (should (eq ignore parse-sexp-ignore-comments))))))))

(ert-deftest jai-ts-mode-scanner-disk-reuse ()
  ;; Alternate fallback and accepted inputs in one scratch buffer.  Always
  ;; parse the reference in a fresh buffer, and compare every record field.
  (jai-ts-mode-test-project '(("main.jai" . "") ("disk.jai" . ""))
    (let ((file (expand-file-name "disk.jai" root)))
      (dolist (jai-ts-mode-index-fast-scan '(nil t))
        (jai-ts-mode-index--with-scratch
          (cl-loop for source in jai-ts-mode-test--scan-ambiguous
                   for i from 0
                   for simple = (nth (% i (length jai-ts-mode-test--scan-simple))
                                     jai-ts-mode-test--scan-simple)
                   do (dolist (text (list source simple))
                        (ert-info (text)
                          (write-region text nil file nil 'silent)
                          (should
                           (equal (jai-ts-mode-index--scan-disk file)
                                  (with-temp-buffer
                                    (insert text)
                                    (jai-ts-mode-index--scan
                                     file (treesit-parser-create 'jai) t))))))))))))

(ert-deftest jai-ts-mode-scanner-disabled-skips-fast-path ()
  (jai-ts-mode-test-project '(("main.jai" . "") ("disk.jai" . "foo :: 1;"))
    (let ((jai-ts-mode-index-fast-scan nil))
      (cl-letf (((symbol-function 'jai-ts-mode-index--fast-scan)
                 (lambda (_) (ert-fail "unexpected scanner call"))))
        (should (jai-ts-mode-index--scan-disk (expand-file-name "disk.jai" root)))))))

(ert-deftest jai-ts-mode-scanner-completion-through-import ()
  (dolist (jai-ts-mode-index-fast-scan '(nil t))
    (dolist (source '("f :: () { // {\n }\nforgotten :: 1;\ng :: () { // }\n }"
                      "flag :: (a == b) { forgotten :: 1; }"
                      "forgotten :: 1; f :: () { s :: #stringα\n } forbidden :: 2; g :: () {\nα\n; }"
                      "forgotten :: 1; using "
                      "forgotten :: 1\n#scope_file;\nforbidden :: 2;"
                      "forgotten :: 1; foo :: () -> value: Foo = .{} { forbidden :: 2; }"))
      (ert-info (source)
        (jai-ts-mode-test-project
            `(("app.jai" . "#import \"Lib\"; main :: () { for| }")
              ("modules/Lib.jai" . ,source))
          (should (equal '("forgotten") (jai-ts-mode-test-candidates))))))))

(provide 'jai-ts-mode-scanner-test)
;;; jai-ts-mode-scanner-test.el ends here
