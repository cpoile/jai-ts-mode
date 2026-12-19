;;; run.el --- Run all Jai mode tests in batch -*- lexical-binding: t; -*-
(require 'ert)
(let ((dir (file-name-directory load-file-name)))
  (add-to-list 'load-path (expand-file-name ".." dir))
  (add-to-list 'load-path dir)
  (dolist (test (directory-files dir t "-test\\.el\\'"))
    (load test nil t)))
(ert-run-tests-batch-and-exit)
