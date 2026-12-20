;;; jai-ts-mode-inline-struct-test.el --- Inline struct and union members -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-inline-struct-targets ()
  "An inline field and its promotion share identity, unlike an overlay."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";
main :: (r: *M.Record) {
    a := r.part.bits;
    b := r.bits;
    c := r.shadow.bits;
    d := r.alt;
    e := r.bits.flag;
}")
        ("modules/Lib.jai" . "Record :: struct {
    using part: struct { bits: Flags; };
    #overlay (part) shadow: union { bits: int; };
    struct { union { alt: int; } }
}
#scope_file Flags :: struct { flag: bool; }"))
    (let ((jai-ts-mode-reference-scope 'application)
          (uses '(("app.jai" 3 16) ("app.jai" 4 11) ("app.jai" 7 11))))
      (dotimes (_ 2)
        (search-forward "bits")
        (should (equal (jai-ts-mode-test-targets "bits") '(("Lib.jai" 2 25))))
        (should (equal (jai-ts-mode-test-targets "bits" t) uses)))
      (search-forward "bits")
      (should (equal (jai-ts-mode-test-targets "bits") '(("Lib.jai" 3 36))))
      (search-forward "alt")
      (should (equal (jai-ts-mode-test-targets "alt") '(("Lib.jai" 4 21))))
      (search-forward "flag")
      (should (equal (jai-ts-mode-test-targets "flag") '(("Lib.jai" 6 30))))
      (with-current-buffer (find-file-noselect "modules/Lib.jai")
        (jai-ts-mode)
        (search-forward "bits")
        (let ((jai-ts-mode-reference-scope 'project))
          (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                    ((symbol-function 'project-files) (lambda (&rest _) '("app.jai"))))
            (should (equal (jai-ts-mode-test-targets "bits" t) uses))))
        (goto-char 1) (insert "// unsaved\n"))
      (should (equal (jai-ts-mode-test-targets "flag") '(("Lib.jai" 7 30)))))))

(ert-deftest jai-ts-mode-inline-struct-branches ()
  "Bare aggregates preserve #if alternatives without exposing named fields."
  (jai-ts-mode-test-project
      '(("app.jai" . "S :: struct {
    struct { top: int; }
    #if FLAG { struct { sub: struct { a: int; }; } }
    else { union { sub: struct { b: int; }; } }
    Named :: struct { hidden: int; }
}
main :: (s: S) { s.sub.a; s.hidden; }"))
    (let* ((entry (car (jai-ts-mode-index-get "S" (jai-ts-mode-index-view))))
           (fields (jai-ts-mode-types--members entry)))
      (should-not (jai-ts-mode-index-branch (car fields)))
      (should (jai-ts-mode-index-branch (cadr fields)))
      (should (jai-ts-mode-index-branch (caddr fields))))
    (search-forward "s.sub")
    (should (equal (jai-ts-mode-test-targets "sub") '(("app.jai" 3 24) ("app.jai" 4 19))))
    (search-forward ".a")
    (should-not (jai-ts-mode-test-targets "a"))
    (search-forward "s.hidden")
    (should-not (jai-ts-mode-test-targets "hidden"))))

(ert-deftest jai-ts-mode-inline-struct-completion ()
  "Support both direct and wrapped annotations without opening nested types."
  (with-temp-buffer
    (insert "sel: struct #type_info_no_size_complaint { alloc: int; }
main :: () {
    local: union { first: int; second: int; };
    sel.|alloc;
    local.|first;
}")
    (delay-mode-hooks (jai-ts-mode))
    (should (equal (jai-ts-mode-test-candidates) '("alloc")))
    (should (equal (sort (jai-ts-mode-test-candidates) #'string<) '("first" "second")))))

(provide 'jai-ts-mode-inline-struct-test)
;;; jai-ts-mode-inline-struct-test.el ends here
