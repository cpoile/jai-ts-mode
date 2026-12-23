;;; jai-ts-mode-tools.el --- Optional source tools for Jai -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(defcustom jai-ts-mode-enable-tools t
  "Enable source tools when entering Jai mode.
Use `jai-ts-mode-tools-mode' to toggle them in the current buffer."
  :type 'boolean :group 'jai-ts)

(defcustom jai-ts-mode-enable-xref t
  "Install Jai source navigation when enabling source tools."
  :type 'boolean :group 'jai-ts)
(defcustom jai-ts-mode-enable-completion t
  "Install completion at point when enabling source tools."
  :type 'boolean :group 'jai-ts)
(defcustom jai-ts-mode-enable-eldoc t
  "Install Eldoc signatures when enabling source tools."
  :type 'boolean :group 'jai-ts)

(defcustom jai-ts-mode-rename-preview nil
  "Show a diff and ask before applying a local or project rename.
This does not affect the compiler trust prompt."
  :type 'boolean :group 'jai-ts)

(defconst jai-ts-mode-tools--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(declare-function jai-ts-mode-rename--run "jai-ts-mode-rename" (prefix))

;;;###autoload
(defun jai-ts-mode-rename (&optional prefix)
  "Rename the Jai identifier at point without saving affected buffers.
Check simple local variables in memory.  With PREFIX, force a compiler
check.  With two universal prefixes, also choose the root and entry
manually.  Only compile trusted projects.
Enable `jai-ts-mode-rename-preview' to review changes before applying them."
  (interactive "P")
  (let ((load-path (cons jai-ts-mode-tools--directory load-path)))
    (require 'jai-ts-mode-rename)
    (jai-ts-mode-rename--run prefix)))

(declare-function jai-ts-mode-rename--undo "jai-ts-mode-rename" ())

;;;###autoload
(defun jai-ts-mode-undo-rename ()
  "Undo the last Jai rename across all affected buffers in this Emacs.
All must still be open, unsaved, writable and unchanged since the rename."
  (interactive)
  (let ((load-path (cons jai-ts-mode-tools--directory load-path)))
    (require 'jai-ts-mode-rename)
    (jai-ts-mode-rename--undo)))

(declare-function jai-ts-mode-stats-report "jai-ts-mode-stats" ())

;;;###autoload
(defun jai-ts-mode-stats ()
  "Show Jai source cache use across buffers without indexing new files."
  (interactive)
  (let ((load-path (cons jai-ts-mode-tools--directory load-path)))
    (require 'jai-ts-mode-stats)
    (let ((report (jai-ts-mode-stats-report)))
      (with-help-window "*Jai Source Statistics*" (princ report)))))

(declare-function jai-ts-mode--parser "jai-ts-mode-scope" (&optional buffer))
(declare-function jai-ts-mode-index-warm "jai-ts-mode-index" ())
(declare-function jai-ts-mode-index-stop "jai-ts-mode-index" ())
(declare-function jai-ts-mode-completion-at-point "jai-ts-mode-completion" ())
(declare-function jai-ts-mode-eldoc "jai-ts-mode-eldoc" (callback &rest ignored))
(declare-function jai-ts-mode-xref-backend "jai-ts-mode-xref" ())

(define-minor-mode jai-ts-mode-tools-mode
  "Toggle Jai source navigation, completion, documentation and idle indexing."
  :group 'jai-ts
  (remove-hook 'completion-at-point-functions #'jai-ts-mode-completion-at-point t)
  (remove-hook 'eldoc-documentation-functions #'jai-ts-mode-eldoc t)
  (remove-hook 'xref-backend-functions #'jai-ts-mode-xref-backend t)
  (when (featurep 'jai-ts-mode-index) (jai-ts-mode-index-stop))
  (when jai-ts-mode-tools-mode
    (let ((load-path (cons jai-ts-mode-tools--directory load-path)))
      (when (or jai-ts-mode-enable-xref jai-ts-mode-enable-completion jai-ts-mode-enable-eldoc)
        (require 'jai-ts-mode-scope)
        (unless (jai-ts-mode--parser)
          (setq jai-ts-mode-tools-mode nil)
          (user-error "Jai source tools require a Jai parser in this buffer")))
      (when jai-ts-mode-enable-xref
        (require 'jai-ts-mode-xref)
        (add-hook 'xref-backend-functions #'jai-ts-mode-xref-backend nil t))
      (when jai-ts-mode-enable-completion
        (require 'jai-ts-mode-completion)
        (add-hook 'completion-at-point-functions #'jai-ts-mode-completion-at-point nil t))
      (when jai-ts-mode-enable-eldoc
        (require 'jai-ts-mode-eldoc)
        (add-hook 'eldoc-documentation-functions #'jai-ts-mode-eldoc nil t))
      (when (or jai-ts-mode-enable-completion jai-ts-mode-enable-eldoc)
        (jai-ts-mode-index-warm)))))

(provide 'jai-ts-mode-tools)
;;; jai-ts-mode-tools.el ends here
