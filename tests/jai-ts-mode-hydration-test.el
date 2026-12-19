;;; jai-ts-mode-hydration-test.el --- Deferred source details -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-eldoc)
(require 'jai-ts-mode-xref)

(ert-deftest jai-ts-mode-hydration-stale-callback ()
  (dolist (change '("// extra line\n" "f :: (other: string) -> int {}"))
    (jai-ts-mode-test-project
        '(("app.jai" . "#import \"Lib\"; main :: () { f(); }")
          ("modules/Lib.jai" . "// original\n\n\nf :: (x: int) -> bool {}\n"))
      (let* ((view (jai-ts-mode-index-view))
             (entry (car (jai-ts-mode-index-get "f" view)))
             (provider (jai-ts-mode-doc-provider view nil))
             (lib (find-file-noselect "modules/Lib.jai")))
        (with-current-buffer lib
          (goto-char (point-min))
          (unless (string-prefix-p "//" change)
            (forward-line 3)
            (delete-region (point) (point-max)))
          (insert change))
        (should-not (funcall provider "f"))
        (should (eq :unknown (jai-ts-mode-entry-line entry)))
        (should-not (jai-ts-mode-entry-parameters entry))
        (with-current-buffer lib (set-buffer-modified-p nil))
        (kill-buffer lib)
        (goto-char (point-min))
        (search-forward "f(") (backward-char)
        (let ((defs (xref-backend-definitions 'jai-ts-mode "f")))
          (should (= 4 (xref-file-location-line (xref-item-location (car defs))))))
        (should (equal "f :: (x: int) -> bool" (jai-ts-mode-doc-signature entry)))))))

(ert-deftest jai-ts-mode-hydration-unverified-position ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"lib.jai\";")
        ("lib.jai" . "// Original.\nf :: (arg: int) {}"))
    (let* ((entry (car (jai-ts-mode-index-get "f" (jai-ts-mode-index-view))))
           (wrong (copy-jai-ts-mode-entry entry)))
      (setf (jai-ts-mode-entry-pos wrong) 1)
      (should (equal (list entry) (jai-ts-mode-index-hydrate-entries (list wrong entry))))
      (should-not (jai-ts-mode-xref--source-item wrong))
      (should (eq :unknown (jai-ts-mode-entry-line wrong)))
      (setf (jai-ts-mode-entry-pos wrong) (jai-ts-mode-entry-pos entry))
      (should (equal "f :: (arg: int)" (jai-ts-mode-doc-signature wrong))))))

(ert-deftest jai-ts-mode-hydration-stale-disk ()
  (dolist (preload '(nil t))
    (jai-ts-mode-test-project
        '(("main.jai" . "#load \"lib.jai\"; main :: () { run(true); }")
          ("lib.jai" . "// doc1\nrun :: (flag: bool) -> int {}"))
      (goto-char (point-min)) (search-forward "{ run")
      (let* ((capf (jai-ts-mode-completion-at-point))
             (provider (plist-get (nthcdr 3 capf) :company-doc-buffer)))
        (when preload (should (funcall provider "run")))
        (write-region "// doc2\nrun :: (text: string) -> bool {}" nil "lib.jai" nil 'silent)
        (should-not (funcall provider "run"))
        (forward-char)
        (should-not (jai-ts-mode-eldoc (lambda (_) (ert-fail "Stale Eldoc"))))
        ;; A fresh lookup may replace the file cache, but a callback captured
        ;; before the change must still refer to its own source version.
        (let ((fresh (car (jai-ts-mode-index-get "run" (jai-ts-mode-index-view)))))
          (should (equal "run :: (text: string) -> bool" (jai-ts-mode-doc-signature fresh))))
        (should-not (funcall provider "run"))))))

(ert-deftest jai-ts-mode-hydration-member-source ()
  (dolist (path '("lib.jai" "alias.jai"))
    (jai-ts-mode-test-project
        `(("main.jai" . ,(format "#load \"%s\"; main :: (v: V) { v.| }" path))
          ("lib.jai" . "V :: struct { old: int; }"))
      (unless (equal path "lib.jai") (make-symbolic-link "lib.jai" path))
      (let ((lib (find-file-noselect "lib.jai")))
        (with-current-buffer lib
          (fundamental-mode)
          (erase-buffer)
          (insert "// unsaved\nV :: struct { modified: int; }")
          (narrow-to-region 1 5))
        (should (equal '("modified") (jai-ts-mode-test-candidates)))
        (with-current-buffer lib
          (should (buffer-narrowed-p))
          (should-not (treesit-parser-list nil 'jai)))))))

(ert-deftest jai-ts-mode-hydration-stale-members ()
  (jai-ts-mode-test-project
      '(("main.jai" . "#load \"lib.jai\"; main :: (v: V) { v.| }")
        ("lib.jai" . "V :: struct { original: int; }"))
    (let ((entry (car (jai-ts-mode-index-get "V" (jai-ts-mode-index-view))))
          (lib (find-file-noselect "lib.jai")))
      (with-current-buffer lib
        (erase-buffer)
        (insert "V :: struct { wrong: int; }"))
      (should-not (jai-ts-mode-types--members entry))
      (should (eq :unknown (jai-ts-mode-entry-members entry)))
      (with-current-buffer lib (set-buffer-modified-p nil))
      (kill-buffer lib)
      (should (equal '("original") (jai-ts-mode-test-candidates))))))

(defun jai-ts-mode-hydration-test--doc ()
  (plist-get (nthcdr 3 (jai-ts-mode-completion-at-point)) :company-doc-buffer))

(ert-deftest jai-ts-mode-hydration-edited-prefix ()
  (dolist (prefix '("main :: () { ru" "x :: ru;"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "run :: (flag: bool) {} " prefix)))
      (goto-char (point-max)) (search-backward "ru") (forward-char 2)
      (let ((doc (jai-ts-mode-hydration-test--doc)))
        (insert "n")
        (should (equal "run :: (flag: bool)\napp.jai"
                       (with-current-buffer (funcall doc "run") (buffer-string))))))))

(ert-deftest jai-ts-mode-hydration-edited-anonymous-and-local ()
  (with-temp-buffer
    (insert "run :: (flag: bool) {} main :: () { ru; }")
    (delay-mode-hooks (jai-ts-mode))
    (search-backward "ru;") (forward-char 2)
    (let ((doc (jai-ts-mode-hydration-test--doc)))
      (search-backward "flag: bool") (replace-match "text: string")
      (should (equal "run :: (text: string)"
                     (with-current-buffer (funcall doc "run") (buffer-string))))))
  (jai-ts-mode-test-project
      '(("app.jai" . "main :: () { V :: struct { value: int; } v: V; v.val; }"))
    (search-forward "v.val")
    (let ((doc (jai-ts-mode-hydration-test--doc)))
      (search-backward "value: int") (replace-match "value: string")
      (should (equal "value: string;\napp.jai"
                     (with-current-buffer (funcall doc "value") (buffer-string)))))))

(ert-deftest jai-ts-mode-hydration-incomplete-overloads ()
  (dolist (warm '(nil t))
    (jai-ts-mode-test-project
        '(("app.jai" . "#load \"lib.jai\"; A :: struct { local_field: int; }
run :: (x: int) -> A {} main :: () { run(true). }")
          ("lib.jai" . "B :: struct { lib_field: int; } run :: (x: bool) -> B {}"))
      (search-forward "run(true)")
      (let* ((jai-ts-mode-index-typing t)
             (view (jai-ts-mode-index-view))
             (entries (jai-ts-mode-index-get "run" view)))
        (should (length= entries 2))
        (when warm (should (jai-ts-mode-index-hydrate-entries entries)))
        (write-region "// moved\nB :: struct { lib_field: int; } run :: (x: bool) -> B {}"
                      nil "lib.jai" nil 'silent)
        (should-not (funcall (jai-ts-mode-doc-provider view nil) "run"))
        (backward-char)
        (should-not (jai-ts-mode-eldoc (lambda (_) (ert-fail "Partial overload"))))
        (forward-char 2)
        (should-not (jai-ts-mode-completion-at-point))))))

(ert-deftest jai-ts-mode-hydration-cached-members ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"lib.jai\"; main :: (v: V) { v. }")
        ("lib.jai" . "V :: struct { old: int; }"))
    (search-forward "v.")
    (should (equal '("old") (nth 2 (jai-ts-mode-completion-at-point))))
    (write-region "V :: struct { new: string; }" nil "lib.jai" nil 'silent)
    (should-not (jai-ts-mode-completion-at-point))))

(provide 'jai-ts-mode-hydration-test)
;;; jai-ts-mode-hydration-test.el ends here
