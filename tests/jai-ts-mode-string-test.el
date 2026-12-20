;;; jai-ts-mode-string-test.el --- Delimited strings -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-string-preserve-content ()
  (let ((literal "#string /* jai /* inner */ */ DONE\n  literal\n\tmore\n    }\n\nDONE;"))
    (with-temp-buffer
      (insert "main :: () {\nx :: " literal "\ny := 1;\n}\n")
      (let ((jai-ts-mode-enable-tools nil)) (jai-ts-mode))
      (indent-region (point-min) (point-max))
      (should (equal (buffer-string)
                     (concat "main :: () {\n    x :: " literal "\n    y := 1;\n}\n"))))))

(ert-deftest jai-ts-mode-string-syntax ()
  (dolist (body '("/* raw" "\"open" "f({ [ //" "*/" "a\\"))
    (with-temp-buffer
      (insert "foo :: 1;\nx :: #string /* jai */ T\n" body "\nT;\nf :: () { fo|; }")
      (jai-ts-mode)
      (font-lock-ensure)
      (goto-char 1)
      (search-forward "jai")
      (should (nth 4 (syntax-ppss)))
      (search-forward "\n")
      (should (nth 3 (syntax-ppss)))
      (should (eq (get-text-property (point) 'face) 'font-lock-string-face))
      (search-forward "T;")
      (should-not (nth 8 (syntax-ppss)))
      (should (member "foo" (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-string-edits ()
  (with-temp-buffer
    (insert "x :: #string TAG\n/* raw\nTAG;\ny :: 2;\n")
    (jai-ts-mode)
    (should-not (nth 8 (syntax-ppss (point-max))))
    (dotimes (i 2)
      (goto-char 1) (search-forward "TAG;") (backward-char)
      (insert "X")
      (when (= i 0) (should (nth 4 (syntax-ppss 22))))
      (should (nth 4 (syntax-ppss (point-max))))
      (goto-char 1) (search-forward "TAGX") (delete-char -1)
      (when (= i 0) (should (nth 3 (syntax-ppss 22))))
      (should-not (nth 8 (syntax-ppss (point-max)))))))

(ert-deftest jai-ts-mode-string-query-reuse ()
  "Editing should never compile the delimited string query per keystroke."
  (let ((jai-ts-mode--string-query nil)
        (jai-ts-mode-enable-tools nil))
    (with-temp-buffer
      (insert "f :: () { foo(); }\nx :: #string TAG\n/* literal\nTAG;")
      (jai-ts-mode)
      (syntax-ppss (point-max))
      (let ((query jai-ts-mode--string-query))
        (should query)
        (dotimes (_ 3)
          (goto-char 1) (search-forward "foo") (insert "o")
          (should-not (nth 8 (syntax-ppss (point-max))))
          (should (eq query jai-ts-mode--string-query)))))))

(provide 'jai-ts-mode-string-test)
;;; jai-ts-mode-string-test.el ends here
