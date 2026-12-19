;;; compare-scanner.el --- Compare accepted fast scans with Tree-sitter -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;; Usage: emacs -Q --batch -L . -l tests/compare-scanner.el FILE-OR-DIR ...

(require 'jai-ts-mode-index)

(unless command-line-args-left (error "Pass at least one file or directory"))
(let ((accepted 0) (fallback 0) (mismatches 0))
  (while command-line-args-left
    (let ((path (expand-file-name (pop command-line-args-left))))
      (dolist (file (if (file-directory-p path)
                        (directory-files-recursively path "\\.jai\\'")
                      (list path)))
        (with-temp-buffer
          (insert-file-contents file)
          (let ((fast (jai-ts-mode-index--fast-scan file)))
            (if (eq fast :fallback)
                (cl-incf fallback)
              (cl-incf accepted)
              (let ((parsed (jai-ts-mode-index--scan file (treesit-parser-create 'jai) t)))
                (while (and fast parsed (equal (car fast) (car parsed)))
                  (pop fast)
                  (pop parsed))
                (when (or fast parsed)
                  (cl-incf mismatches)
                  (message "%s\n  Fast scanner %S\n  Tree-sitter  %S"
                           file (car fast) (car parsed))))))))))
  (message "%d accepted, %d fallbacks, %d mismatches" accepted fallback mismatches)
  (when (or (zerop accepted) (> mismatches 0)) (kill-emacs 1)))
;;; compare-scanner.el ends here
