;;; jai-ts-mode-doc-test.el --- Optional source tools -*- lexical-binding: t; -*-
(require 'jai-ts-mode-index-test)

(ert-deftest jai-ts-mode-doc-overloads ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; main :: () { M.ru; }")
        ("modules/Lib.jai" . "// First.\nrun :: (v: int) -> int {}\n// Second.\nrun :: (s: string) {}"))
    (goto-char 1) (search-forward "M.ru")
    (let* ((result (jai-ts-mode-completion-at-point))
           (doc (plist-get (nthcdr 3 result) :company-doc-buffer)))
      (insert "n")
      (let ((text (with-current-buffer (funcall doc "run") (buffer-string))))
        (should (string-match-p "run :: (v: int) -> int\n\nFirst." text))
        (should (string-match-p "run :: (s: string)\n\nSecond." text))
        (should (string-match-p "Lib.jai" text))))))

(ert-deftest jai-ts-mode-doc-shadowing ()
  (with-temp-buffer
    (insert "value :: 1; main :: () {\n// Local value.\nvalue := 3;\nval; }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "val;") (forward-char 3)
    (let ((doc (plist-get (nthcdr 3 (jai-ts-mode-completion-at-point)) :company-doc-buffer)))
      (insert "u")
      (should (equal (with-current-buffer (funcall doc "value") (buffer-string))
                     "value := 3;\n\nLocal value.")))))

(ert-deftest jai-ts-mode-tools-toggle ()
  (with-temp-buffer
    (let ((jai-ts-mode-enable-tools nil)) (delay-mode-hooks (jai-ts-mode)))
    (should-not jai-ts-mode-tools-mode)
    (jai-ts-mode-tools-mode 1)
    (should (memq #'jai-ts-mode-eldoc eldoc-documentation-functions))
    (should (memq #'jai-ts-mode-completion-at-point completion-at-point-functions))
    (should (memq #'jai-ts-mode-xref-backend xref-backend-functions))
    (let ((jai-ts-mode-index-typing t)) (jai-ts-mode-index-visible))
    (jai-ts-mode-tools-mode -1)
    (should-not jai-ts-mode-index--snapshots)
    (should-not (memq #'jai-ts-mode-index--changed after-change-functions))
    (should-not (memq #'jai-ts-mode-eldoc eldoc-documentation-functions))
    (should-not (memq #'jai-ts-mode-completion-at-point completion-at-point-functions))
    (should-not (memq #'jai-ts-mode-xref-backend xref-backend-functions))))

(ert-deftest jai-ts-mode-tools-inactive-callback ()
  (with-temp-buffer
    (insert "foo :: 1; main :: () { fo; }")
    (jai-ts-mode)
    (search-backward "fo;") (forward-char 2)
    (let ((doc (plist-get (nthcdr 3 (jai-ts-mode-completion-at-point)) :company-doc-buffer)))
      (should (funcall doc "foo"))
      (insert "o")
      (jai-ts-mode-tools-mode -1)
      (should-not (funcall doc "foo"))
      (should-not jai-ts-mode-index--snapshots)
      (should-not (memq #'jai-ts-mode-index--changed after-change-functions)))))

(ert-deftest jai-ts-mode-tools-no-parser ()
  (with-temp-buffer
    (should-error (jai-ts-mode-tools-mode 1) :type 'user-error)
    (should-not jai-ts-mode-tools-mode)
    (should-not (memq #'jai-ts-mode-completion-at-point completion-at-point-functions))))

(ert-deftest jai-ts-mode-doc-later-local ()
  (with-temp-buffer
    (insert "main :: (formal: int) { ru; run :: (x: int) {} }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "ru;") (forward-char 2)
    (let ((doc (plist-get (nthcdr 3 (jai-ts-mode-completion-at-point)) :company-doc-buffer)))
      (insert "n")
      (should (equal (with-current-buffer (funcall doc "formal") (buffer-string)) "formal: int"))
      (should (equal (with-current-buffer (funcall doc "run") (buffer-string)) "run :: (x: int)")))))

(ert-deftest jai-ts-mode-doc-at-point-module ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\";\nmain :: () { M.run(1); }")
        ("modules/Lib.jai" . "// Take a step.\nrun :: (size: int) -> bool {}"))
    (search-forward "M.run")
    (let ((end (point)))
      (narrow-to-region (- end 3) end)
      (dotimes (i 4)
        (let ((pos (+ (point-min) i)))
          (goto-char pos)
          (let ((doc (jai-ts-mode-doc-at-point)))
            (should (equal doc "run :: (size: int) -> bool\n\nTake a step.\nLib.jai"))
            (should (eq 'font-lock-function-name-face (get-text-property 0 'face doc))))
          (should (= pos (point)))
          (should (= 3 (- (point-max) (point-min))))))
      (should-not (get-file-buffer (expand-file-name "modules/Lib.jai"))))))

(ert-deftest jai-ts-mode-doc-at-point-shadowing ()
  (with-temp-buffer
    (insert "value :: 100;
S :: struct {
  // Stored value.
  value: int;
}
main :: (s: S) {
  // Local value.
  value := 3;
  s.value = value;
  v := S.{value = 1};
  // value
  log(\"value\");
}")
    (delay-mode-hooks (jai-ts-mode))
    (goto-char 1)
    (pcase-dolist (`(,use ,expected)
                   '(("value:" "Stored value.") ("value :=" "Local value.")
                     ("s.value" "Stored value.") ("= value" "Local value.")
                     (".{value" "Stored value.")))
      (search-forward use)
      (search-backward "value")
      (should (string-search expected (jai-ts-mode-doc-at-point)))
      (forward-char 5))
    (dotimes (_ 2) (search-forward "value") (should-not (jai-ts-mode-doc-at-point)))))

(ert-deftest jai-ts-mode-doc-at-point-overloads ()
  (with-temp-buffer
    (insert "// Numeric.\nread :: (v: int) {}\n// Text.\nread :: (v: string) {}\n"
            "main :: () { read(1); read(unknown); missing; }")
    (delay-mode-hooks (jai-ts-mode))
    (goto-char 1)
    (search-forward "read(1") (backward-char 2)
    (should (equal "read :: (v: int)\n\nNumeric." (jai-ts-mode-doc-at-point)))
    (search-forward "read")
    (let ((doc (jai-ts-mode-doc-at-point)))
      (should (string-search "Numeric." doc))
      (should (string-search "Text." doc)))
    (search-forward "missing")
    (should-not (jai-ts-mode-doc-at-point))
    (search-backward "read")
    (jai-ts-mode-tools-mode -1)
    (should-not (jai-ts-mode-doc-at-point))))

(ert-deftest jai-ts-mode-doc-syntax-and-comment ()
  (with-temp-buffer
    (insert "// Use the default.\n//\n// Keep this paragraph.\n"
            "open_file :: (path: string, length := 32) -> bool {}\n"
            "S :: struct { size: int; }\n"
            "main :: (s: S) { open_file(\"x\"); s.size; }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "open_file(")
    (let ((doc (jai-ts-mode-doc-at-point)))
      (should (equal doc (concat "open_file :: (path: string, length := 32) -> bool\n\n"
                                 "Use the default.\n\nKeep this paragraph.")))
      (pcase-dolist (`(,token . ,face)
                     '(("string" . font-lock-type-face) ("32" . font-lock-number-face)
                       ("bool" . font-lock-type-face) ("Use" . nil)))
        (should (eq face (get-text-property (string-search token doc) 'face doc))))
      (search-forward "open_file")
      (let* ((cap (jai-ts-mode-completion-at-point))
             (provider (plist-get (nthcdr 3 cap) :company-doc-buffer)))
        (should (equal-including-properties
                 doc (with-current-buffer (funcall provider "open_file") (buffer-string))))))
    (search-forward "s.size")
    (let ((field (jai-ts-mode-doc-at-point)))
      (should (equal "size: int;" field))
      (should (eq (get-text-property 6 'face field) 'font-lock-type-face)))))

(ert-deftest jai-ts-mode-doc-no-empty-comment-gap ()
  (jai-ts-mode-test-project
      '(("app.jai" . "//   \nblank :: (x: int) {}\nmain :: () { blank(2); }"))
    (search-forward "blank(")
    (backward-char)
    (let ((doc (jai-ts-mode-doc-at-point)))
      (should (equal "blank :: (x: int)\napp.jai" doc))
      (should (eq (get-text-property (string-search "app.jai" doc) 'face doc) 'shadow)))))

(ert-deftest jai-ts-mode-doc-cached-argument-faces ()
  (with-temp-buffer
    (insert "f :: (a: int, b: bool) {} main :: () { f(1, true); }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "f(")
    (let ((doc (jai-ts-mode-doc-at-point)) first second)
      (cl-letf (((symbol-function 'jai-ts-mode-doc--render)
                 (lambda (&rest _) (ert-fail "Repeated signature was reparsed"))))
        (search-forward "f(")
        (jai-ts-mode-eldoc (lambda (text) (setq first text)))
        (search-forward ", ")
        (jai-ts-mode-eldoc (lambda (text) (setq second text))))
      (let ((i (string-search "int" doc)) (b (string-search "bool" doc)))
        (should (equal '(eldoc-highlight-function-argument font-lock-type-face)
                       (get-text-property i 'face first)))
        (should (eq 'font-lock-type-face (get-text-property b 'face first)))
        (should (eq 'font-lock-type-face (get-text-property i 'face second)))
        (should (equal '(eldoc-highlight-function-argument font-lock-type-face)
                       (get-text-property b 'face second)))
        (should (eq 'font-lock-type-face (get-text-property i 'face doc)))))))

(ert-deftest jai-ts-mode-doc-repeated-overloads ()
  (with-temp-buffer
    (dotimes (i 40) (insert (format "f :: (a: T%d) {}\n" i)))
    (insert "main :: () { f(unknown); }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "unknown")
    (let (first)
      (jai-ts-mode-eldoc (lambda (s) (setq first s)))
      (should (length= (split-string first "\n") 40))
      (cl-letf (((symbol-function 'jai-ts-mode-doc--render)
                 (lambda (&rest _) (ert-fail "Overloads were reparsed"))))
        (should (jai-ts-mode-eldoc (lambda (s) (should (equal-including-properties first s)))))))))

(ert-deftest jai-ts-mode-doc-font-lock-features ()
  (with-temp-buffer
    (insert "n := 42;")
    (delay-mode-hooks (jai-ts-mode))
    (goto-char 1)
    ;; Isolate the settings before modifying the enabled features in place.
    (setq-local treesit-font-lock-settings (copy-tree treesit-font-lock-settings))
    (should (eq 'font-lock-number-face (get-text-property 5 'face (jai-ts-mode-doc-at-point))))
    (treesit-font-lock-recompute-features nil '(number))
    (should-not (get-text-property 5 'face (jai-ts-mode-doc-at-point)))))

(ert-deftest jai-ts-mode-doc-multiline-struct-preview ()
  (with-temp-buffer
    (insert "// Mapping.\nTable :: struct (Key: Type,\n  Value: Type) {}")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "Table")
    (let ((doc (jai-ts-mode-doc-at-point)))
      (should (equal "Table :: struct (Key: Type,\n\nMapping." doc))
      (should (eq 'font-lock-type-face (get-text-property 0 'face doc)))
      (should (eq 'font-lock-keyword-face (get-text-property 9 'face doc))))))

(provide 'jai-ts-mode-doc-test)
