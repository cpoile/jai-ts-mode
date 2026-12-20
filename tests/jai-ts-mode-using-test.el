;;; jai-ts-mode-using-test.el --- Local using promotions -*- lexical-binding: t; -*-
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-eldoc-test)

(ert-deftest jai-ts-mode-using-completion ()
  (pcase-dolist
      (`(,source ,expected)
       '(("f :: (using v: V) { fou| }" ("found" "four"))
         ("f :: (v: V) { using v; fou| }" ("found" "four"))
         ("f :: (using,only(found) v: *V) { { fou|; } }" ("found"))
         ("f :: (v: V) { { using,except(found) v; fou|; } }" ("four"))
         ("f :: () { using,only(found) v: V; fou|; }" ("found"))
         ("f :: () { using v := V.{}; fou|; }" ("found" "four"))
         ("f :: () { using v: V; v.fou|; }" ("found" "four"))
         ("f :: () { { using v := V.{}; } fou|; }" nil)
         ("f :: () { v := V.{}; using v; { v: W; fou|; } }" ("found" "four"))
         ("f :: (v: V) { fou|; using v; }" nil)
         ("f :: (v: V) { { using v; } fou|; }" nil)
         ("f :: (using v: V) { inner :: () { fou|; } }" nil)
         ("f :: (using v: V) { w: W; w.fou| }" nil)
         ("f :: (v: V) { using,map(change) v; fou|; }" nil)
         ("f :: (v: Unknown) { using v; fou|; }" nil)
         ("f :: (using a: V, using b: V) { fou|; }" nil)))
    (with-temp-buffer
      (insert "V :: struct { found, four: int; } W :: struct { other: int; } " source)
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source)
        (should (equal (sort (jai-ts-mode-test-candidates) #'string<) expected))))))

(ert-deftest jai-ts-mode-using-receivers ()
  (pcase-dolist
      (`(,source ,expected)
       '(("f :: (using v: V) { child.|; }" ("good"))
         ("f :: (v: V) { using v; run(1).|; }" ("good"))
         ("f :: (using v: V) { state = .|; }" ("READY"))
         ("f :: (using v: Box(Good)) { child.|; }" ("good"))
         ("f :: (using v: V) { child: Bad; child.|; }" ("bad"))
         ("f :: (using v: V, using w: V) { child.|; }" nil)
         ("f :: () { using v := V.{}; child.|; }" ("good"))))
    (with-temp-buffer
      (insert "Good :: struct { good: int; } Bad :: struct { bad: int; }
State :: enum { READY; } Box :: struct ($T: Type) { child: T; }
child: Bad; run :: (count: int) -> Bad {} state: Bad;
V :: struct { child: Good; run :: (count: int) -> Good {} state: State; } " source)
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should (equal (jai-ts-mode-test-candidates) expected))))))

(ert-deftest jai-ts-mode-using-named-argument ()
  (jai-ts-mode-test-project
      '(("app.jai" . "run :: (count: int) {}
V :: struct { run :: (count: int) {} }
f :: (using v: V) { run(count = 1); }"))
    (search-forward "run(count")
    (let ((defs (xref-backend-definitions 'jai-ts-mode "count")))
      (should (length= defs 1))
      (should (= 2 (xref-file-location-line (xref-item-location (car defs))))))))

(ert-deftest jai-ts-mode-using-doc-and-xref ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; found :: 1; f :: (using v: M.V) { fou; }")
        ("modules/Lib.jai" . "V :: struct {\n// Field.\nfound: int;\n}"))
    (search-forward "fou;") (backward-char)
    (let* ((capf (jai-ts-mode-completion-at-point))
           (doc (plist-get (nthcdr 3 capf) :company-doc-buffer)))
      (should (equal '("found") (all-completions "fou" (nth 2 capf))))
      (dolist (suffix '("" "nd"))
        (insert suffix)
        (should (equal "found: int;\n\nField.\nLib.jai"
                       (with-current-buffer (funcall doc "found") (buffer-string)))))
      (let ((loc (xref-item-location (car (xref-backend-definitions 'jai-ts-mode "found")))))
        (should (string-suffix-p "Lib.jai" (xref-file-location-file loc)))
        (should (= 3 (xref-file-location-line loc)))))))

(ert-deftest jai-ts-mode-using-eldoc ()
  (should (equal "run :: (count: int)"
                 (jai-ts-mode-test-eldoc
                  "V :: struct { run :: (count: int) {} } f :: (v: V) { using v; run(|); }"))))

(ert-deftest jai-ts-mode-using-references ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"other.jai\"; V :: struct { found: int; }\nfound :: 1;")
        ("other.jai" . "f :: (using v: V) { found; }\n\
g :: (v: V) { found; using v; found;\n\
    { found := 2; found; } }\n\
h :: () { found; }"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "found")
      (should (equal '(1 2)
                     (mapcar (lambda (x) (xref-file-location-line (xref-item-location x)))
                             (xref-backend-references 'jai-ts-mode "found")))))))

(provide 'jai-ts-mode-using-test)
