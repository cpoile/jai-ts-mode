;;; jai-ts-mode-alignment-test.el --- Aligned identifier navigation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-inference-test)

(ert-deftest jai-ts-mode-alignment-round-trip ()
  "A padded field has one identity and preserves each source span."
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"lib.jai\";
go :: (using v: S, unrelated: Other) {
    v.file_indices;
    v.file\\ _indices;
    v.file\\    _indices;
    v.fi\\\tle_\\  indices;
    v.file\\_indices;
    file\\  _indices;
    a := S.{file\\   _indices = 0};
    unrelated.file_indices;
    v.file_indices_extra;
    v.File_indices;
    // v.file_indices
    print(\"file_indices\");
}")
        ("lib.jai" . "S :: struct {
    file\\ _indices: int;
}
Other :: struct { file_indices: int; }"))
    (let ((jai-ts-mode-reference-scope 'application)
          (expected '(("app.jai" 3 6) ("app.jai" 4 6) ("app.jai" 5 6)
                      ("app.jai" 6 6) ("app.jai" 7 6) ("app.jai" 8 4) ("app.jai" 9 12))))
      (dolist (use expected)
        (ert-info (use)
          (goto-char 1) (forward-line (1- (cadr use))) (forward-char (nth 2 use))
          (should (equal "file_indices" (xref-backend-identifier-at-point 'jai-ts-mode)))
          (should (equal (jai-ts-mode-test-targets "file_indices") '(("lib.jai" 2 4))))
          (should (= 14 (xref-match-length (car (xref-backend-definitions 'jai-ts-mode "file_indices")))))
          (should (equal (jai-ts-mode-test-targets "file_indices" t) expected))))
      (with-current-buffer (find-file-noselect "lib.jai")
        (jai-ts-mode)
        (goto-char 1) (forward-line 1) (forward-char 5)
        (should (equal (jai-ts-mode-test-targets "file_indices" t) expected))
        (should (equal (mapcar #'xref-match-length (xref-backend-references 'jai-ts-mode "file_indices"))
                       '(12 14 17 17 13 15 16)))
        (dotimes (i 14)
          (move-to-column (+ 4 i))
          (should (equal "file_indices" (xref-backend-identifier-at-point 'jai-ts-mode))))))))

(ert-deftest jai-ts-mode-alignment-continuation ()
  "Anchor xrefs to the first line and retain the entire identifier width."
  (jai-ts-mode-test-project
      '(("app.jai" . "Foo :: struct {
    in\\\n  dex: int;
}
run :: (v: Fo\\  o) {
    v.i\\\n   ndex;
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "in\\")
      (should (equal (jai-ts-mode-test-targets "index" t) '(("app.jai" 6 6))))
      (let ((hit (car (xref-backend-references 'jai-ts-mode "index"))))
        (should (= 10 (xref-match-length hit)))
        (should (equal "    v.i\\    ndex;" (xref-item-summary hit))))
      (search-forward "ndex;")
      (backward-char)
      (should (equal (jai-ts-mode-test-targets "index") '(("app.jai" 2 4))))
      (should (= 9 (xref-match-length (car (xref-backend-definitions 'jai-ts-mode "index"))))))))

(ert-deftest jai-ts-mode-alignment-lexical ()
  "A bare use under using must not steal references from a shadowing local."
  (jai-ts-mode-test-project
      '(("app.jai" . "S :: struct { file_indices: int; }
f :: (using v: S) {
    file\\   _indices;
    file\\ _indices := 1;
    file_indices += 1;
    fi\\  le_indices += 2;
    v.file_indices;
    File_indices := 1;
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "file_indices")
      (should (equal (jai-ts-mode-test-targets "file_indices" t) '(("app.jai" 3 4) ("app.jai" 7 6))))
      (search-forward "file\\ _indices")
      (should (equal (jai-ts-mode-test-targets "file_indices" t) '(("app.jai" 5 4) ("app.jai" 6 4))))
      (search-forward "file_indices")
      (should (equal (jai-ts-mode-test-targets "file_indices") '(("app.jai" 4 4)))))))

(ert-deftest jai-ts-mode-alignment-unopened ()
  "A file with only an aligned spelling must survive both prefilters."
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"lib.jai\"; #load \"use.jai\";\nf :: () { do_work(); }")
        ("lib.jai" . "do\\  _work :: () {}")
        ("use.jai" . "g :: () { do_wo\\   rk(); }"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "do_work")
      (dolist (jai-ts-mode-reference-prefilter '(elisp ripgrep))
        (should (equal (jai-ts-mode-test-targets "do_work") '(("lib.jai" 1 0))))
        (should (equal (jai-ts-mode-test-targets "do_work" t) '(("app.jai" 2 10) ("use.jai" 1 10))))))))

(ert-deftest jai-ts-mode-alignment-long-name ()
  (let ((name (make-string 2000 ?a)))
    (jai-ts-mode-test-project
        (list (cons "app.jai" (concat "main :: () {\n    " name " := 1;\n    another := 0;\n    a\\  "
                                      (substring name 1) " += 2;\n}")))
      (search-forward " := 1") (backward-char 5)
      (should (equal (jai-ts-mode-test-targets name t) '(("app.jai" 4 4)))))))

(ert-deftest jai-ts-mode-alignment-completion ()
  (should (equal '("file_indices")
                 (jai-ts-mode-inference-test "S :: struct { file\\    _indices: int; }
f :: (s: S) { s.| }"))))

(ert-deftest jai-ts-mode-alignment-typed-completion ()
  (dolist (prefix '("file\\ _i" "file\\    _i" "fi\\\tle\\ _i" "file\\\n  _i" "file\\_i" "file\\ "))
    (with-temp-buffer
      (insert "S :: struct { file_indices: int; }\nf :: (v: S) { v." prefix "; }")
      (jai-ts-mode)
      (backward-char 3)
      (let* ((cap (jai-ts-mode-completion-at-point))
             (candidate (if (string-suffix-p " " prefix)
                            (concat prefix "_indices") (concat prefix "ndices")))
             (props (nthcdr 3 cap)))
        (should cap)
        (should (equal (buffer-substring-no-properties (car cap) (cadr cap)) prefix))
        (should (equal (all-completions prefix (nth 2 cap)) (list candidate)))
        (should (funcall (plist-get props :annotation-function) candidate))
        (should (buffer-live-p (funcall (plist-get props :company-doc-buffer) candidate)))
        (completion-at-point)
        (should (looking-back (regexp-quote candidate) (line-beginning-position 0)))))))

(ert-deftest jai-ts-mode-alignment-mid-symbol ()
  (dolist (text '("|file\\ _indices" "fi|le\\ _indices" "file\\| _indices" "file\\ _i|n\\ dices"))
    (with-temp-buffer
      (insert "S :: struct { file_indices: int; }\nf :: (v: S) { v." text "; }")
      (jai-ts-mode)
      (search-backward "|") (delete-char 1)
      (let ((before (buffer-string)))
        (completion-at-point)
        (should (equal before (buffer-string)))))))

(ert-deftest jai-ts-mode-alignment-candidate-case ()
  (let ((completion-ignore-case t))
    (should (equal '("File\\ _indices" "file\\ _indices")
                   (jai-ts-mode-inference-test
                    "S :: struct { file: int; File_indices, file_indices: int; }
f :: (v: S) { v.fILE\\ |; }")))))

(ert-deftest jai-ts-mode-alignment-local-completion ()
  (should (equal '("my\\ _local")
                 (jai-ts-mode-inference-test "f :: () { my_local := 1; my\\ _l|; }"))))

(provide 'jai-ts-mode-alignment-test)
;;; jai-ts-mode-alignment-test.el ends here
