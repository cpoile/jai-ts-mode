;;; jai-ts-mode-cache.el --- Bound the working set of Jai editing hints -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'cl-lib)

(defvar jai-ts-mode-snapshot-limit)
(defvar-local jai-ts-mode-index--snapshots nil)
(defvar jai-ts-mode-cache--lru nil "Most recently used (BUFFER NAMESPACE TIME) records first.")
(defvar jai-ts-mode-cache--timer nil)
(defvar jai-ts-mode-cache--transient nil
  "Non-nil in temporary reference searches that must not evict editing hints.")
(defvar jai-ts-mode-cache--evictions 0)
(defconst jai-ts-mode-cache--lifetime 30)

(defun jai-ts-mode-cache--schedule ()
  "Keep at most one timer, with no timer in batch Emacs."
  (cond
   ((null jai-ts-mode-cache--lru)
    (when jai-ts-mode-cache--timer
      (cancel-timer jai-ts-mode-cache--timer)
      (setq jai-ts-mode-cache--timer nil)))
   ((not (or noninteractive jai-ts-mode-cache--timer))
    (setq jai-ts-mode-cache--timer
          (run-at-time jai-ts-mode-cache--lifetime nil #'jai-ts-mode-cache--expire)))))

(defun jai-ts-mode-cache--trim (now)
  "Remove least recently used or long-unused snapshots at NOW."
  (let ((limit (max 0 jai-ts-mode-snapshot-limit)) (count 0))
    (setq jai-ts-mode-cache--lru
          (cl-loop for item in jai-ts-mode-cache--lru
                   for (buffer namespace time) = item
                   when (buffer-live-p buffer)
                   if (and (< count limit) (< (- now time) jai-ts-mode-cache--lifetime))
                   do (cl-incf count) and collect item
                   else do (with-current-buffer buffer
                             (when (assoc namespace jai-ts-mode-index--snapshots)
                               (setq jai-ts-mode-index--snapshots
                                     (assoc-delete-all namespace jai-ts-mode-index--snapshots))
                               (cl-incf jai-ts-mode-cache--evictions))))))
  (jai-ts-mode-cache--schedule))

(defcustom jai-ts-mode-snapshot-limit 8
  "Maximum number of recently used buffer and namespace snapshots.
This budget is shared across buffers.  Zero disables snapshot retention.
File declarations are cached independently."
  :type 'natnum :group 'jai-ts
  :set (lambda (symbol value)
         (set-default symbol value)
         (jai-ts-mode-cache--trim (float-time))))

(defun jai-ts-mode-cache--expire ()
  (setq jai-ts-mode-cache--timer nil)
  (jai-ts-mode-cache--trim (float-time)))

(defun jai-ts-mode-cache-forget ()
  "Remove the current buffer from the snapshot cache."
  (setq jai-ts-mode-index--snapshots nil
        jai-ts-mode-cache--lru (assq-delete-all (current-buffer) jai-ts-mode-cache--lru))
  (remove-hook 'kill-buffer-hook #'jai-ts-mode-cache-forget t)
  (remove-hook 'change-major-mode-hook #'jai-ts-mode-cache-forget t)
  (jai-ts-mode-cache--schedule))

(defun jai-ts-mode-cache-store (namespace snapshot)
  "Save SNAPSHOT for NAMESPACE and promote it on every use."
  ;; Idle indexing can be interrupted by input.  Register before publishing
  ;; and keep eviction and publication together in a short critical section.
  (let ((inhibit-quit t))
    (unless jai-ts-mode-cache--transient
      (let ((now (float-time)) (buffer (current-buffer)))
        (add-hook 'kill-buffer-hook #'jai-ts-mode-cache-forget nil t)
        (add-hook 'change-major-mode-hook #'jai-ts-mode-cache-forget nil t)
        (setq jai-ts-mode-cache--lru
              (cons (list buffer namespace now)
                    (cl-remove-if (lambda (item) (and (eq buffer (car item))
                                                      (equal namespace (cadr item))))
                                  jai-ts-mode-cache--lru)))
        (jai-ts-mode-cache--trim now)))
    (when (or jai-ts-mode-cache--transient (> jai-ts-mode-snapshot-limit 0))
      (setf (alist-get namespace jai-ts-mode-index--snapshots nil nil #'equal) snapshot))))

(provide 'jai-ts-mode-cache)
;;; jai-ts-mode-cache.el ends here
