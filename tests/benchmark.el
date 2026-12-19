;;; benchmark.el --- Measure Jai editing latency on a local project -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'jai-ts-mode)
(require 'jai-ts-mode-index)

(defun jai-ts-mode-bench--measure (label repeats fn)
  (garbage-collect)
  (let ((start (float-time)) (gc gcs-done))
    (dotimes (_ repeats)
      (unless (funcall fn) (error "%s returned no result" label)))
    (princ (format "%-18s %8.2f ms/call  %d GC(s)\n" label
                   (/ (* 1000 (- (float-time) start)) repeats) (- gcs-done gc)))))

(unless (and noninteractive (= 2 (length command-line-args-left)))
  (error "Pass a Jai source file and a literal call prefix ending in ("))
(let ((file (expand-file-name (pop command-line-args-left)))
      (prefix (pop command-line-args-left))
      (create-lockfiles nil)
      (enable-local-variables nil)
      (enable-local-eval nil))
  (unless (and (not (file-remote-p file)) (string-suffix-p "(" prefix))
    (error "Expected a local file and a call prefix ending in ("))
  (dolist (kind '(eldoc completion))
    (clrhash jai-ts-mode-index--files)
    (clrhash jai-ts-mode-index--edges)
    (with-temp-buffer
      (insert-file-contents file)
      (setq buffer-file-name file default-directory (file-name-directory file))
      (jai-ts-mode)
      (goto-char (point-min))
      (let ((case-fold-search nil)) (search-forward prefix))
      (when (eq kind 'completion) (backward-char))
      (let ((last (char-before)) (full (point))
            (fn (if (eq kind 'eldoc)
                    (lambda () (jai-ts-mode-eldoc #'ignore))
                  #'jai-ts-mode-completion-at-point)))
        (jai-ts-mode-bench--measure (format "%s cold" kind) 1 fn)
        (jai-ts-mode-bench--measure (format "%s warm" kind) 10 fn)
        (jai-ts-mode-bench--measure
         (format "%s edited" kind) 10
         (lambda ()
           (cond ((eq kind 'eldoc) (insert " "))
                 ((< (point) full) (insert last))
                 ((memq (char-syntax (or (char-before (1- (point))) 32)) '(?w ?_))
                  (delete-char -1))
                 (t (save-excursion (forward-char) (insert " "))))
           (funcall fn)))
        (princ (format "%d source files indexed\n" (hash-table-count jai-ts-mode-index--files)))))))
