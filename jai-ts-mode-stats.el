;;; jai-ts-mode-stats.el --- Inspect the Jai source caches -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-index)

;; Approximate the dominant allocations on 64-bit Emacs.  Walking the entire
;; object graph with an identity table would itself cost substantial memory.
(defun jai-ts-mode-stats--payload (value)
  (cond ((stringp value) (+ 32 (string-bytes value)))
        ((consp value)
         (cl-loop for item in value sum (+ 16 (jai-ts-mode-stats--payload item))))
        ((jai-ts-mode-entry-p value)
         (+ 16 (* 8 (length value))
            (cl-loop for item across value
                     unless (or (eq item (jai-ts-mode-entry-file value))
                                (eq item (jai-ts-mode-entry-module value))
                                (eq item (jai-ts-mode-entry-version value))
                                (memq item jai-ts-mode-index--kinds))
                     sum (jai-ts-mode-stats--payload item))))
        (t 0)))

(defun jai-ts-mode-stats--records (&optional sources)
  "Add cached files to SOURCES and sample up to 512 retained records."
  (let ((count 0) (records 0) (size 0) (samples 0) (next 0))
    (unless sources (setq sources (make-hash-table :test #'eq)))
    (maphash (lambda (_ data) (puthash (cdr data) t sources)) jai-ts-mode-index--files)
    (maphash (lambda (items _) (cl-incf count (length items))) sources)
    (let ((stride (max 1 (ceiling count 512))))
      (maphash
       (lambda (items _)
         (let ((end (+ records (length items))))
           (when (< next end)
             (setq items (nthcdr (- next records) items))
             (while items
               (cl-incf samples)
               (cl-incf size (jai-ts-mode-stats--payload (car items)))
               (cl-incf next stride)
               (setq items (nthcdr stride items))))
           (setq records end)))
       sources))
    (list count (if (zerop samples) 0 (/ (* count size) samples)) samples)))

(defun jai-ts-mode-stats--table-size (table &optional exports)
  "Estimate table storage, including shallow copies of exported declarations."
  (let ((bytes (+ 64 (* 32 (hash-table-size table)))))
    (maphash (lambda (_ entries)
               (cl-incf bytes (* 16 (length entries)))
               (when exports
                 (dolist (e entries)
                   (when (jai-ts-mode-entry-module e)
                     (cl-incf bytes (+ 16 (* 8 (length e))))))))
             table)
    bytes))

(defun jai-ts-mode-stats-collect ()
  "Return a plist of current global cache statistics.  Do not scan sources."
  (let ((sources (make-hash-table :test #'eq))
        (bases (make-hash-table :test #'eq))
        (buffers 0) (snapshots 0) (tables 0) (overlays 0))
    (dolist (buf (buffer-list))
      (puthash (buffer-local-value 'jai-ts-mode-index--current buf) t sources)
      (when-let* ((items (buffer-local-value 'jai-ts-mode-index--snapshots buf)))
        (cl-incf buffers)
        (dolist (item items)
          (cl-incf snapshots)
          (puthash (nth 3 (cdr item)) t sources)
          (let ((view (nth 4 (cdr item))))
            (if (hash-table-p view)
                (progn
                  (cl-incf tables (jai-ts-mode-stats--table-size view t))
                  (when-let* ((mods (gethash view jai-ts-mode-index--table-modules)))
                    (cl-incf tables (+ 64 (* 32 (hash-table-size mods))))))
              (let ((base (jai-ts-mode-index--view-base view))
                    (overlay (jai-ts-mode-index--view-overlay view)))
                (cl-incf overlays (hash-table-count overlay))
                (cl-incf tables (jai-ts-mode-stats--table-size overlay))
                (when-let* ((matches (jai-ts-mode-index--view-matches view)))
                  ;; The list points at existing names.  Only the query is copied.
                  (cl-incf tables (+ (* 16 (length matches))
                                     (jai-ts-mode-stats--payload (cadr matches)))))
                (unless (gethash base bases)
                  (puthash base t bases)
                  (dolist (source (jai-ts-mode-index--base-sources base))
                    (puthash (cdr source) t sources))
                  (cl-incf tables (* 16 (length (jai-ts-mode-index--base-names base))))
                  (when-let* ((buckets (jai-ts-mode-index--base-buckets base)))
                    (cl-incf tables (+ 16 (* 8 (length buckets))))
                    (cl-loop for bucket across buckets
                             do (cl-incf tables (* 16 (length bucket)))))
                  (when-let* ((mods (jai-ts-mode-index--base-modules base)))
                    (cl-incf tables (+ 64 (* 32 (hash-table-size mods)))))
                  (cl-incf tables (jai-ts-mode-stats--table-size (jai-ts-mode-index--base-public base)))
                  (cl-incf tables (jai-ts-mode-stats--table-size (jai-ts-mode-index--base-imports base) t)))))))))
    (let ((records (jai-ts-mode-stats--records sources)))
      (list :files (hash-table-count jai-ts-mode-index--files)
            :edges (hash-table-count jai-ts-mode-index--edges)
            :records (car records) :samples (nth 2 records)
            :file-bytes (cadr records) :view-bytes tables
            :buffers buffers :snapshots snapshots :overrides overlays
            :applications (hash-table-count bases)))))

(defun jai-ts-mode-stats-report ()
  "Format the current statistics for a help buffer."
  (let ((s (jai-ts-mode-stats-collect)))
    (format (concat "Jai source tools  ·  All buffers\n\n"
                    "Indexed files          %8d\nDeclaration records    %8d\n"
                    "Loader checks cached   %8d\nShared indexes in use  %8d\n"
                    "Buffers with snapshots %8d\nSnapshots              %8d / %d\n"
                    "File-specific names    %8d\nLRU and age evictions  %8d\n\n"
                    "Cache                     Hits    Misses\n"
                    "Files                 %8d  %8d\nApplications          %8d  %8d\n"
                    "Editing snapshots     %8d  %8d\n\n"
                    "Estimated Lisp storage\n"
                    "Declarations           %8.2f MiB\nVisibility tables      %8.2f MiB\n"
                    "Total                  %8.2f MiB\n\n"
                    "Counts are session-wide. Estimates sample %d declaration records\n"
                    "and count each shared index once. Excludes loader-only records,\n"
                    "buffer text, native syntax trees, allocator overhead and process\n"
                    "memory.\n")
            (plist-get s :files) (plist-get s :records) (plist-get s :edges)
            (plist-get s :applications) (plist-get s :buffers)
            (plist-get s :snapshots) jai-ts-mode-snapshot-limit (plist-get s :overrides)
            jai-ts-mode-cache--evictions jai-ts-mode-index--file-hits jai-ts-mode-index--file-misses
            jai-ts-mode-index--application-hits jai-ts-mode-index--application-misses
            jai-ts-mode-index--snapshot-hits jai-ts-mode-index--snapshot-misses
            (/ (plist-get s :file-bytes) 1048576.0) (/ (plist-get s :view-bytes) 1048576.0)
            (/ (+ (plist-get s :file-bytes) (plist-get s :view-bytes)) 1048576.0)
            (plist-get s :samples))))

(provide 'jai-ts-mode-stats)
;;; jai-ts-mode-stats.el ends here
