;;; jai-ts-mode-ripgrep.el --- Optional Jai reference prefilter -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-index)

(defcustom jai-ts-mode-reference-prefilter 'auto
  "How to rule out files before checking Jai references with Tree-sitter.
`auto' tries ripgrep for large searches, falling back to grep on
remote hosts without ripgrep.  `elisp' always uses Emacs.  `ripgrep' also
tries small searches.  All choices check visiting buffers in Emacs."
  :type '(choice (const auto) (const elisp) (const ripgrep))
  :group 'jai-ts)

(defconst jai-ts-mode-ripgrep--minimum-files 128
  "Minimum number of unchecked disk sources for automatic filtering.")

(defconst jai-ts-mode-ripgrep--argument-budget
  (if (memq system-type '(windows-nt ms-dos cygwin)) 24000 96000)
  "Approximate byte budget for file arguments per invocation.")

(defun jai-ts-mode-ripgrep--batch (program pattern batch misses)
  "Record verified misses from one BATCH of (FILE . VERSION) pairs.
Treat malformed output or a process error as an inconclusive search."
  (with-temp-buffer
    (let* ((coding-system-for-read 'utf-8-unix)
           (coding-system-for-write 'utf-8-unix)
           (status (apply #'call-process program nil '(t nil) nil
                          "--no-config" "--color" "never" "--text" "--encoding" "none"
                          "--files-without-match" "--null" "-e" pattern "--" (mapcar #'car batch)))
           (pending (make-hash-table :test #'equal))
           verified)
      (when (equal status 0)
        (dolist (pair batch) (puthash (car pair) (cdr pair) pending))
        (goto-char (point-min))
        (catch 'invalid
          (while (not (eobp))
            (let* ((start (point))
                   (path (and (search-forward "\0" nil t)
                              (buffer-substring-no-properties start (1- (point))))))
              (unless (gethash path pending) (throw 'invalid nil))
              (push (cons path (gethash path pending)) verified)
              (remhash path pending)))
          ;; Omitted paths are inconclusive, even on a successful exit.
          (dolist (pair verified) (puthash (car pair) (cdr pair) misses)))))))

(defun jai-ts-mode-ripgrep--pattern (name &optional grep)
  "Match possible spellings of NAME, using extended regexp syntax for GREP."
  ;; Keep possible prefixes of aligned names even across line breaks,
  ;; and leave control bytes and coding cookies for Emacs to decode.
  (concat (unless grep "(?-u:")
          "(^|[^a-zA-Z_])(" name "($|[^a-zA-Z_0-9])|"
          (substring name 0 1) "[a-zA-Z_0-9]*\\\\)"
          "|-\\*-|(^|[^a-zA-Z_0-9])"
          (if grep "[cC][oO][dD][iI][nN][gG][[:blank:]]*:|[^[:print:][:space:]]"
            "(?i:coding[ \\t]*:)|[\\x00\\x1b])")))

(defun jai-ts-mode-ripgrep--run (program name pending misses)
  "Filter PENDING sources for NAME, honoring the platform's argument limit."
  (let ((pattern (jai-ts-mode-ripgrep--pattern name))
        (size 0) batch)
    (dolist (pair pending)
      (let ((cost (+ 4 (string-bytes (car pair)))))
        (when (and batch (> (+ size cost) jai-ts-mode-ripgrep--argument-budget))
          (jai-ts-mode-ripgrep--batch program pattern batch misses)
          (setq batch nil size 0))
        (push pair batch)
        (cl-incf size cost)))
    (when batch (jai-ts-mode-ripgrep--batch program pattern batch misses))))

(defun jai-ts-mode-ripgrep--enabled-p (files name)
  (and (memq jai-ts-mode-reference-prefilter '(auto ripgrep))
       (not coding-system-for-read)
       (let ((case-fold-search nil))
         (string-match-p (rx bos (+ (any "a-zA-Z0-9_")) eos) name))
       (or (eq jai-ts-mode-reference-prefilter 'ripgrep)
           (not (length< files jai-ts-mode-ripgrep--minimum-files)))))

(defun jai-ts-mode-ripgrep--remote-misses (name misses)
  "Record explicit misses for NAME under the remote project directory."
  (with-temp-buffer
    (let* ((process-file-side-effects nil)
           (coding-system-for-read 'utf-8-unix)
           (status
            (if (executable-find "rg" t)
                (process-file "rg" nil t nil "--no-config" "--text" "--encoding" "none"
                              "--files-without-match" "--null" "--hidden" "--no-ignore"
                              "--glob" "*.jai" "-e" (jai-ts-mode-ripgrep--pattern name) "--" ".")
              (process-file "grep" nil t nil "-raELZ" "--include=*.jai"
                            "-e" (jai-ts-mode-ripgrep--pattern name t) "--" "."))))
      ;; grep may exit 1 if no file contains the name.
      (when (memq status '(0 1))
        (goto-char (point-min))
        (while (looking-at "\\.\\([/\\\\]\\)\\([^\0]+\\)\0")
          ;; Native Windows tools use backslashes even under a Unix shell.
          (let ((path (match-string 2)))
            (when (equal (match-string 1) "\\")
              (setq path (subst-char-in-string ?\\ ?/ path)))
            (puthash (concat default-directory path) t misses))
          (goto-char (match-end 0)))))))

(defun jai-ts-mode-ripgrep-remote-candidates (files name root)
  "Keep FILES unless the remote host rules out NAME.
Recompute before each cache lookup to avoid statting every remote file.
Only explicit misses under ROOT count, never unreported paths or files
with visiting buffers."
  (if (not (jai-ts-mode-ripgrep--enabled-p files name))
      files
    (let ((default-directory (file-name-as-directory (expand-file-name root)))
          (misses (make-hash-table :test #'equal)))
      (condition-case nil
          (jai-ts-mode-ripgrep--remote-misses name misses)
        (file-error nil))
      (seq-remove
       (lambda (file)
         (and (gethash file misses)
              (not (gethash file (car jai-ts-mode-index--buffers)))
              (not (gethash (abbreviate-file-name file) (cdr jai-ts-mode-index--buffers)))
              (member (assoc-default file file-coding-system-alist #'string-match-p)
                      '(nil undecided (undecided)))))
       files))))

(defun jai-ts-mode-ripgrep-prefilter (files name misses)
  "Prime MISSES for NAME using only the explicit FILES from the resolver.
Skip special file handlers and ambiguous encodings.  The normal
scan rechecks disk versions and uses the search's visiting buffer map."
  (when (jai-ts-mode-ripgrep--enabled-p files name)
    (condition-case nil
        (when-let* ((program (executable-find "rg")))
          (let (pending)
            (dolist (file files)
              ;; The regular scan checks existing misses for staleness.
              (when-let* (((not (gethash file misses)))
                          ;; Windows can reinterpret UTF-8 arguments in the ANSI
                          ;; code page.  Leave these paths to the Emacs scan.
                          ((or (not (eq system-type 'windows-nt))
                               (not (string-match-p (rx (not ascii)) file))))
                          ((not (find-file-name-handler file 'insert-file-contents)))
                          ((member (assoc-default file file-coding-system-alist #'string-match-p)
                                   '(nil undecided (undecided))))
                          (version (jai-ts-mode-index--version file))
                          ((not (bufferp (car version))))
                          ((file-regular-p file)) ((file-readable-p file)))
                (push (cons file version) pending)))
            (when (or (eq jai-ts-mode-reference-prefilter 'ripgrep)
                      (not (length< pending jai-ts-mode-ripgrep--minimum-files)))
              (jai-ts-mode-ripgrep--run program name pending misses))))
      ;; A missing executable, oversized argv or inaccessible path leaves
      ;; the unfiltered sources for the ordinary Elisp scan.
      (file-error nil))))

(provide 'jai-ts-mode-ripgrep)
;;; jai-ts-mode-ripgrep.el ends here
