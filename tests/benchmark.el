;;; benchmark.el --- Measure Jai editing latency on a local project -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'jai-ts-mode)
(require 'jai-ts-mode-index)
(require 'jai-ts-mode-eldoc)
(require 'jai-ts-mode-completion)
(require 'jai-ts-mode-xref)

(defun jai-ts-mode-bench--measure (label repeats fn)
  (garbage-collect)
  (let ((start (float-time)) (gc gcs-done) (seconds gc-elapsed))
    (dotimes (_ repeats)
      (unless (funcall fn) (error "%s returned no result" label)))
    (princ (format "%-18s %9.3f ms/call  %d GC(s), %.1f ms total in GC\n" label
                   (/ (* 1000 (- (float-time) start)) repeats) (- gcs-done gc)
                   (* 1000 (- gc-elapsed seconds))))))

(defun jai-ts-mode-bench--find-call (prefix)
  "Find PREFIX outside comments and strings at an identifier boundary."
  (let ((case-fold-search nil)
        (pattern (concat (when (memq (char-syntax (aref prefix 0)) '(?w ?_)) "\\_<")
                         (regexp-quote prefix))))
    (while (progn
             (re-search-forward pattern)
             (save-excursion (nth 8 (syntax-ppss (1- (point)))))))
    (princ (format "Matched %s at line %d\n" prefix (line-number-at-pos)))))

(defun jai-ts-mode-bench--run (file prefix)
  (let ((create-lockfiles nil) (enable-local-variables nil) (enable-local-eval nil))
    (unless (and (not (file-remote-p file)) (string-suffix-p "(" prefix))
      (error "Expected a local file and a call prefix ending in ("))
    (dolist (kind '(index eldoc completion doc xref))
      (clrhash jai-ts-mode-index--files)
      (clrhash jai-ts-mode-index--edges)
      (clrhash jai-ts-mode-index--access)
      (clrhash jai-ts-mode-index--applications)
      (with-temp-buffer
        (insert-file-contents file)
        (setq buffer-file-name file default-directory (file-name-directory file))
        (jai-ts-mode)
        (goto-char (point-min))
        (jai-ts-mode-bench--find-call prefix)
        (unless (eq kind 'eldoc) (backward-char))
        (let* ((name (save-excursion
                       (unless (eq kind 'eldoc)
                         (let ((end (point)))
                           (skip-syntax-backward "w_")
                           (buffer-substring-no-properties (point) end)))))
               (full (point))
               (last (char-before))
               (fn (pcase kind
                     ('index (lambda () (let ((jai-ts-mode-index-typing t)) (jai-ts-mode-index-view))))
                     ('eldoc (lambda () (jai-ts-mode-eldoc #'ignore)))
                     ('completion
                      (lambda ()
                        (when-let* ((cap (jai-ts-mode-completion-at-point))
                                    (typed (buffer-substring-no-properties (car cap) (point))))
                          (member name (all-completions typed (nth 2 cap))))))
                     ('doc (lambda ()
                             (when-let* ((cap (jai-ts-mode-completion-at-point))
                                         (doc (plist-get (nthcdr 3 cap) :company-doc-buffer)))
                               (funcall doc name))))
                     ('xref (lambda () (xref-backend-definitions 'jai-ts-mode name))))))
          (when (eq kind 'xref) (backward-char))
          (jai-ts-mode-bench--measure (format "%s cold" kind) 1 fn)
          (jai-ts-mode-bench--measure (format "%s warm" kind) 10 fn)
          (jai-ts-mode-bench--measure
           (format "%s edited" kind) 10
           (lambda ()
             (cond ((and (eq kind 'completion) (> (length name) 1))
                    (if (= (point) full) (delete-char -1) (insert last)))
                   (t (save-excursion
                        (unless (eq kind 'eldoc) (search-forward "("))
                        (insert " "))))
             (funcall fn)))
          (princ (format "%d source files indexed\n" (hash-table-count jai-ts-mode-index--files))))))))

(defun jai-ts-mode-bench--generate (root files)
  "Build one application with FILES 500-line units under ROOT."
  (let ((default-directory root))
    (make-directory "world")
    (with-temp-file "main.jai"
      (insert "main :: () { p : Point_0; sprint(p.x, 1.0); }\n")
      (dotimes (i files)
        (insert (format "#load \"world/%d.jai\";\n" i))
        (with-temp-file (format "world/%d.jai" i)
          (dotimes (j 25)
            (let ((k (+ (* i 25) j)))
              (insert (format "Point_%d :: struct {
    x, y, z: float;
    velocity: float;
    flags: u32;
}

// Advance a simulated entity by one time step.
%s :: (delta: float, scale: float) -> float {
    state: Point_%d;
    state.velocity = scale;
    state.x += delta * state.velocity;
    if state.x > 100 {
        state.x = 0;
        state.flags = 1;
    }
    return state.x;
}

MAX_SPEED_%d :: 100.0;

" k (if (= (1+ k) (* files 25)) "sprint" (format "advance_%d" k)) k k)))))))))

(unless (and noninteractive (= 2 (length command-line-args-left)))
  (error "Pass FILE CALL-PREFIX or --generate FILE-COUNT"))
(let ((target (pop command-line-args-left)) (arg (pop command-line-args-left)))
  (if (not (equal target "--generate"))
      (jai-ts-mode-bench--run (expand-file-name target) arg)
    (unless (string-match-p (rx bos (in "1-9") (* digit) eos) arg)
      (error "Expected a positive file count"))
    (let* ((root (file-name-as-directory (make-temp-file "jai-benchmark-" t)))
           ;; Do not pull in an arbitrary installed SDK's Preload.jai.
           (jai-ts-mode-jai-directory root))
      (unwind-protect
          (progn
            (jai-ts-mode-bench--generate root (string-to-number arg))
            (jai-ts-mode-bench--run (expand-file-name "main.jai" root) "sprint("))
        (delete-directory root t)))))
