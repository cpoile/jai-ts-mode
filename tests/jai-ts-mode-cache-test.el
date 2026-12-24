;;; jai-ts-mode-cache-test.el --- Source cache tests -*- lexical-binding: t; -*-
(require 'jai-ts-mode-index-test)

(ert-deftest jai-ts-mode-cache-shared-application ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"unit.jai\"; #import \"Lib\"; #scope_file secret :: 1;")
        ("unit.jai" . "shared :: 3; #scope_file local :: 2;")
        ("modules/Lib.jai" . "external :: 4;"))
    (let* ((jai-ts-mode-index-typing t)
           (first (jai-ts-mode-index-view))
           (unit (find-file-noselect "unit.jai"))
           (second (with-current-buffer unit (jai-ts-mode-index-view))))
      (should (eq (jai-ts-mode-index--view-base first) (jai-ts-mode-index--view-base second)))
      (should-not (jai-ts-mode-index-get "local" first))
      (should-not (jai-ts-mode-index-get "secret" second))
      (should (jai-ts-mode-index-get "local" second))
      (should (jai-ts-mode-index-get "secret" first))
      (should (eq (jai-ts-mode-index-get "external" first)
                  (jai-ts-mode-index-get "external" second)))
      (with-current-buffer (find-file-noselect "modules/Lib.jai")
        (goto-char 1) (insert "edited :: 2;"))
      (should (jai-ts-mode-index-get "edited" (jai-ts-mode-index-view)))
      (with-current-buffer unit (goto-char 1) (insert "new :: 9;"))
      (should (jai-ts-mode-index-get "new" (jai-ts-mode-index-view)))
      (should-not (jai-ts-mode-index-get "new" first)))))

(ert-deftest jai-ts-mode-cache-names-survive-overlay-removals ()
  (jai-ts-mode-test-project '(("app.jai" . "first :: 1; second :: 2; third :: 3;"))
    (let* ((jai-ts-mode-index-typing t)
           (before (jai-ts-mode-index-view))
           (names (jai-ts-mode-index-names before)))
      (should (eq names (jai-ts-mode-index-names before)))
      (goto-char 1) (search-forward "second") (replace-match "renamed")
      (let ((after (jai-ts-mode-index-names (jai-ts-mode-index-view))))
        (should-not (member "second" after))
        (should (member "renamed" after)))
      (should (member "second" (jai-ts-mode-index-names before)))
      (should-not (member "renamed" (jai-ts-mode-index-names before))))))

(ert-deftest jai-ts-mode-cache-private-import-and-removal ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"unit.jai\"; #scope_file #import \"Lib\";")
        ("unit.jai" . "shared :: 3;")
        ("modules/Lib.jai" . "external :: 4;"))
    (let* ((jai-ts-mode-index-typing t)
           (unit (find-file-noselect "unit.jai")))
      (should (gethash "external" (jai-ts-mode-index-visible)))
      (with-current-buffer unit
        (should-not (gethash "external" (jai-ts-mode-index-visible)))
        (erase-buffer) (insert "new :: 1;")
        (let ((view (jai-ts-mode-index-view)))
          (should-not (jai-ts-mode-index-get "shared" view))
          (should-not (member "shared" (jai-ts-mode-index-names view)))
          (should (jai-ts-mode-index-get "new" view)))))))

(ert-deftest jai-ts-mode-cache-saved-and-overloaded ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"u.jai\"; f :: (s: string) {}")
        ("u.jai" . "old :: 1; f :: (a: int) {}"))
    (let ((jai-ts-mode-index-typing t) (unit (find-file-noselect "u.jai")))
      (should (gethash "old" (jai-ts-mode-index-visible)))
      (with-current-buffer unit
        (should (equal buffer-file-name (jai-ts-mode-entry-file
                                        (car (gethash "f" (jai-ts-mode-index-visible))))))
        (goto-char 1) (delete-char 3) (insert "new") (save-buffer))
      (should-not (gethash "old" (jai-ts-mode-index-visible)))
      (should (gethash "new" (jai-ts-mode-index-visible))))))

(ert-deftest jai-ts-mode-cache-new-module ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\"; #import \"Other\";")
        ("sdk/modules/Lib.jai" . "fallback :: 1;"))
    (let ((jai-ts-mode-index-typing t))
      (should (jai-ts-mode-index-get "fallback" (jai-ts-mode-index-view)))
      (make-directory "modules")
      (dolist (name '("Other" "Lib"))
        (let ((buf (find-file-noselect (concat "modules/" name ".jai"))))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (insert name "_name :: 3;") (save-buffer))
                (should (jai-ts-mode-index-get (concat name "_name") (jai-ts-mode-index-view))))
            (kill-buffer buf))))
      (should-not (jai-ts-mode-index-get "fallback" (jai-ts-mode-index-view))))))

(ert-deftest jai-ts-mode-cache-revert-before-conditional-load ()
  "Replacing a constant with a block must keep the following #load visible."
  (let ((tail "\n#if TRACING {\n    #load \"trace.jai\";\n}\nmain :: () { write_trace(); }\n"))
    (jai-ts-mode-test-project
        (list (cons "main.jai" (concat "TRACING :: true;" tail))
              '("trace.jai" . "write_trace :: () {}"))
      (let ((parser (jai-ts-mode--parser))
            (jai-ts-mode-reference-scope 'application)
            (main buffer-file-name))
        (should (jai-ts-mode-index--loads main))
        (write-region (concat "TRACING :: #run -> bool {\n    for args {}\n    return true;\n}" tail)
                      nil main nil 'silent)
        ;; Another change hook can request a parse between the deletion
        ;; and insertion.  Auto-revert preserves the mode and its parser.
        (add-hook 'after-change-functions
                  (lambda (&rest _) (treesit-parser-root-node parser)) nil t)
        (revert-buffer t t t)
        (should (eq parser (jai-ts-mode--parser)))
        (should-not (treesit-parser-included-ranges parser))
        (goto-char (point-min))
        (search-forward "#load")
        (should (equal "compiler_directive" (treesit-node-type (treesit-node-at (- (point) 5) 'jai))))
        (with-current-buffer (find-file-noselect "trace.jai")
          (jai-ts-mode)
          (goto-char (point-min))
          (should (equal (mapcar #'xref-item-location
                                 (xref-backend-references 'jai-ts-mode "write_trace"))
                         (list (xref-make-file-location main 8 13)))))))))

(ert-deftest jai-ts-mode-cache-jump-after-partial-parse ()
  "A full parse can restore missing declarations without a text edit."
  (jai-ts-mode-test-project
      '(("main.jai" . "advance :: () {}\npoll_steps :: () {}\nrun :: () { poll_steps(); }"))
    (let ((parser (jai-ts-mode--parser))
          (tick (buffer-chars-modified-tick))
          (jai-ts-mode-reference-scope 'application))
      (goto-char (point-min))
      (forward-line 1)
      (treesit-parser-set-included-ranges parser (list (cons (point-min) (point))))
      (let ((jai-ts-mode-index-typing t))
        (should (gethash "advance" (jai-ts-mode-index-visible)))
        (should-not (gethash "poll_steps" (jai-ts-mode-index-visible))))
      (treesit-parser-set-included-ranges parser nil)
      (should (= tick (buffer-chars-modified-tick)))
      (goto-char (point-max))
      (search-backward "poll_steps")
      (should (equal (mapcar #'xref-item-location
                             (xref-backend-definitions 'jai-ts-mode "poll_steps"))
                     (list (xref-make-file-location buffer-file-name 2 0))))
      (search-backward "poll_steps")
      (should (equal (mapcar #'xref-item-location
                             (xref-backend-references 'jai-ts-mode "poll_steps"))
                     (list (xref-make-file-location buffer-file-name 3 12)))))))

(ert-deftest jai-ts-mode-cache-jump-validates-disk ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\";") ("sdk/modules/Lib.jai" . "original :: 1;"))
    (let ((jai-ts-mode-index--application-hits 0))
      (should (gethash "original" (jai-ts-mode-index-visible)))
      (should (gethash "original" (jai-ts-mode-index-visible)))
      (should (= 1 jai-ts-mode-index--application-hits))
      (write-region "replacement :: 2;" nil "sdk/modules/Lib.jai" nil 'silent)
      (should (gethash "replacement" (jai-ts-mode-index-visible)))
      (make-directory "modules")
      (write-region "local :: 3;" nil "modules/Lib.jai" nil 'silent)
      (should (gethash "local" (jai-ts-mode-index-visible)))
      (should-not (gethash "replacement" (jai-ts-mode-index-visible)))
      (write-region "builtin :: 4;" nil "sdk/modules/Preload.jai" nil 'silent)
      (should (gethash "builtin" (jai-ts-mode-index-visible)))
      (delete-file "modules/Lib.jai")
      (should (gethash "replacement" (jai-ts-mode-index-visible))))))

(ert-deftest jai-ts-mode-cache-load-order-independent-of-first-buffer ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"b.jai\"; #load \"a.jai\";")
        ("b.jai" . "f :: (x: int) {}") ("a.jai" . "f :: (x: string) {}"))
    (let ((jai-ts-mode-entry-file buffer-file-name))
      (with-current-buffer (find-file-noselect "b.jai")
        (should (equal buffer-file-name (jai-ts-mode-entry-file
                                        (car (gethash "f" (jai-ts-mode-index-visible)))))))
      (should (equal '("a.jai" "b.jai")
                     (mapcar (lambda (e) (file-name-nondirectory (jai-ts-mode-entry-file e)))
                             (gethash "f" (jai-ts-mode-index-visible))))))))

(ert-deftest jai-ts-mode-cache-symlink-loads ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"src/unit.jai\"; #load \"alias/unit.jai\"; #load \"unit.jai\";")
        ("src/unit.jai" . "one :: 1;") ("src/other.jai" . "two :: 2;"))
    (skip-unless (condition-case nil
                     (progn (make-symbolic-link "src" "alias")
                            (make-symbolic-link "src/unit.jai" "unit.jai") t)
                   (file-error nil)))
    (should (= 2 (length (jai-ts-mode-index--application))))
    (jai-ts-mode-test-replace-link "src/other.jai" "unit.jai")
    (should (= 3 (length (jai-ts-mode-index--application))))
    (should (gethash "two" (jai-ts-mode-index-visible)))
    (write-region "updated :: 3;" nil "src/other.jai" nil 'silent)
    (should (gethash "updated" (jai-ts-mode-index-visible)))
    (with-current-buffer (find-file-noselect "src/other.jai")
      (goto-char 1) (insert "unsaved :: 4;"))
    (should (gethash "unsaved" (jai-ts-mode-index-visible)))))

(ert-deftest jai-ts-mode-cache-cycle-overload-order ()
  (jai-ts-mode-test-project
      '(("a.jai" . "#load \"b.jai\";")
        ("b.jai" . "#load \"c.jai\"; f :: (x: int) {}")
        ("c.jai" . "#load \"a.jai\"; f :: (x: string) {}"))
    (let ((jai-ts-mode-index-typing t))
      (with-current-buffer (find-file-noselect "b.jai") (jai-ts-mode-index-view))
      (should (equal (gethash "f" (jai-ts-mode-index-visible))
                     (let ((jai-ts-mode-index-typing nil))
                       (gethash "f" (jai-ts-mode-index-visible))))))))

(ert-deftest jai-ts-mode-cache-relative-sdk ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"sub/b.jai\"; #import \"Lib\";")
        ("sub/b.jai" . "f :: 1;") ("sdk/modules/Lib.jai" . "app_lib :: 1;")
        ("sub/sdk/modules/Lib.jai" . "sub_lib :: 1;"))
    (let ((jai-ts-mode-entry-file buffer-file-name) (jai-ts-mode-jai-directory "sdk"))
      (with-current-buffer (find-file-noselect "sub/b.jai")
        (should (gethash "sub_lib" (jai-ts-mode-index-visible))))
      (should (gethash "app_lib" (jai-ts-mode-index-visible)))
      (should-not (gethash "sub_lib" (jai-ts-mode-index-visible))))))

(ert-deftest jai-ts-mode-cache-anonymous-loads ()
  (jai-ts-mode-test-project
      '(("app.jai" . "") ("unit.jai" . "#load \"nested.jai\";") ("nested.jai" . "nested :: 3;"))
    (with-temp-buffer
      (insert "#load \"unit.jai\";")
      (delay-mode-hooks (jai-ts-mode))
      (dolist (jai-ts-mode-index-typing '(t nil))
        (should (jai-ts-mode-index-get "nested" (jai-ts-mode-index-view)))))))

(ert-deftest jai-ts-mode-cache-lru ()
  (let ((jai-ts-mode-cache--lru nil) (jai-ts-mode-snapshot-limit 2)
        (jai-ts-mode-cache--timer nil) (noninteractive t))
    (with-temp-buffer
      (jai-ts-mode-cache-store nil 'app)
      (jai-ts-mode-cache-store "M" 'module)
      (jai-ts-mode-cache-store nil 'app)
      (let ((other (generate-new-buffer " *jai-lru*")))
        (unwind-protect
            (with-current-buffer other
              (jai-ts-mode-cache-store nil 'other)
              (should (length= jai-ts-mode-cache--lru 2)))
          (kill-buffer other)))
      (should (equal jai-ts-mode-index--snapshots '((nil . app))))
      (should (length= jai-ts-mode-cache--lru 1))
      (jai-ts-mode-cache--trim (+ 31 (float-time)))
      (should-not jai-ts-mode-index--snapshots)
      (should-not jai-ts-mode-cache--lru)
      (let ((jai-ts-mode-snapshot-limit 0) (jai-ts-mode-cache--evictions 0))
        (jai-ts-mode-cache-store "disabled" 'unused)
        (should (zerop jai-ts-mode-cache--evictions))
        (should-not jai-ts-mode-index--snapshots)))))

(ert-deftest jai-ts-mode-cache-private-alias ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#scope_file Lib :: #import \"Lib\"; using Lib;")
        ("modules/Lib.jai" . "external :: 1;"))
    (let ((jai-ts-mode-index-typing t))
      (should (gethash "external" (jai-ts-mode-index-visible)))
      (goto-char (point-max)) (insert " Lib :: 3;")
      (should-not (gethash "external" (jai-ts-mode-index-visible))))))

(ert-deftest jai-ts-mode-cache-gc-scope ()
  (let ((gc-cons-threshold 2147483648) (gc-cons-percentage 0.25)
        (jai-ts-mode-index-gc-threshold 8388608))
    (should-error
     (jai-ts-mode-index-with-gc
       (should (= gc-cons-threshold 8388608))
       (should (zerop gc-cons-percentage))
       (error "Cancelled scan")))
    (should (= gc-cons-threshold 2147483648))
    (should (= gc-cons-percentage 0.25))
    (let ((gc-cons-threshold 800000))
      (jai-ts-mode-index-with-gc
        (should (= gc-cons-threshold 8388608))
        (should (zerop gc-cons-percentage)))
      (should (= gc-cons-threshold 800000))
      (should (= gc-cons-percentage 0.25)))
    (let ((jai-ts-mode-index-gc-threshold nil))
      (jai-ts-mode-index-with-gc (should (= gc-cons-threshold 2147483648))))))

(ert-deftest jai-ts-mode-cache-gc-on-miss-only ()
  (jai-ts-mode-test-project '(("app.jai" . "foo :: 1;"))
    (let ((jai-ts-mode-index-typing t) (gc-cons-threshold 2147483648)
          (jai-ts-mode-index-gc-threshold 8388608) seen)
      (cl-letf (((symbol-function 'jai-ts-mode-index--dependencies)
                 (lambda (&rest _) (push gc-cons-threshold seen) (list (make-hash-table)))))
        (jai-ts-mode-index-view)
        (jai-ts-mode-index-view)
        (should (equal seen '(8388608)))
        (should (= gc-cons-threshold 2147483648))))))

(ert-deftest jai-ts-mode-cache-jump-reuses-base-across-local-edits ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"unit.jai\"; #import \"Lib\"; main :: () { external(); }")
        ("unit.jai" . "helper :: () {}")
        ("modules/Lib.jai" . "external :: () {}")
        ("modules/Extra.jai" . "extra :: () {}"))
    (let ((jai-ts-mode-index--application-hits 0)
          (jai-ts-mode-index--application-misses 0))
      (should (gethash "external" (jai-ts-mode-index-visible)))
      (should (= 1 jai-ts-mode-index--application-misses))
      ;; Body and ordinary declaration edits reuse the validated base for app.jai.
      (goto-char (point-max))
      (insert "\nadded :: () {}")
      (let ((visible (jai-ts-mode-index-visible)))
        (should (gethash "added" visible))
        (should (gethash "external" visible))
        (should (= 1 jai-ts-mode-index--application-hits))
        (should (= 1 jai-ts-mode-index--application-misses)))
      ;; Sibling buffers cannot reuse app.jai's stale base-public; they must rebuild.
      (with-current-buffer (find-file-noselect "unit.jai")
        (should (gethash "added" (jai-ts-mode-index-visible)))
        (should (= 2 jai-ts-mode-index--application-misses)))
      ;; Adding an import must invalidate and rebuild the base.
      (goto-char (point-max))
      (insert "\n#import \"Extra\";")
      (should (gethash "extra" (jai-ts-mode-index-visible)))
      (should (= 3 jai-ts-mode-index--application-misses))
      ;; Expired TTL with unchanged disk files still validates and reuses the base.
      (maphash (lambda (_ base) (setf (jai-ts-mode-index--base-expires base) 0))
               jai-ts-mode-index--applications)
      (let ((hits jai-ts-mode-index--application-hits))
        (should (gethash "extra" (jai-ts-mode-index-visible)))
        (should (= (1+ hits) jai-ts-mode-index--application-hits))))))

(ert-deftest jai-ts-mode-cache-jump-self-import-invalidates ()
  (jai-ts-mode-test-project
      '(("modules/Self.jai" . "#import \"Self\"; orig :: 1;"))
    (let ((jai-ts-mode-index--application-misses 0))
      (should (gethash "orig" (jai-ts-mode-index-visible)))
      (should (= 1 jai-ts-mode-index--application-misses))
      (goto-char (point-min))
      (search-forward "orig :: 1;")
      (replace-match "fresh :: 2;")
      (let ((visible (jai-ts-mode-index-visible)))
        (should (gethash "fresh" visible))
        (should-not (gethash "orig" visible))
        (should (= 2 jai-ts-mode-index--application-misses))))))

(ert-deftest jai-ts-mode-cache-lazy-hydration ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\"; main :: () { p: Alias; p.x; helper(1); }")
        ("modules/Lib.jai" . "Point :: struct { x: int; }\nA, Alias :: int, Point;\n// Doc line.\nhelper :: (n: int) -> int { return n; }\n"))
    (let* ((view (jai-ts-mode-index-view))
           (entry (car (jai-ts-mode-index-get "helper" view))))
      ;; Unopened files remain lightweight until detail fields are requested.
      (should (eq :unknown (jai-ts-mode-entry-line entry)))
      (should-not (jai-ts-mode-entry-parameters entry))
      ;; Eldoc / doc / xref / type alias hydration populates exact details.
      (should (string-match-p "helper :: (n: int) -> int" (jai-ts-mode-doc-signature entry)))
      (should (equal "Doc line." (jai-ts-mode-entry-doc entry)))
      (should (= 4 (jai-ts-mode-entry-line entry)))
      ;; Multi-name constant alias in unopened file hydrates its paired type.
      (goto-char (point-min))
      (search-forward "p.x")
      (let ((defs (xref-backend-definitions 'jai-ts-mode "x")))
        (should (length= defs 1))
        (should (string-suffix-p "Lib.jai"
                                 (xref-file-location-file (xref-item-location (car defs)))))))))

(ert-deftest jai-ts-mode-cache-hydrate-buffer-without-parser ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\"; main :: () { helper(1); }")
        ("modules/Lib.jai" . "// Plain text buffer.\nhelper :: (n: int) -> int { return n; }\n"))
    (let* ((view (jai-ts-mode-index-view))
           (entry (car (jai-ts-mode-index-get "helper" view)))
           (plain (let ((auto-mode-alist nil)) (find-file-noselect "modules/Lib.jai"))))
      (unwind-protect
          (progn
            (should-not (jai-ts-mode--parser plain))
            (should (eq :unknown (jai-ts-mode-entry-line entry)))
            (should (string-match-p "helper :: (n: int) -> int"
                                    (jai-ts-mode-doc-signature entry))))
        (kill-buffer plain)))))

(ert-deftest jai-ts-mode-cache-input-interruption ()
  (with-temp-buffer
    (let ((jai-ts-mode-cache--lru nil) (jai-ts-mode-snapshot-limit 1))
      (catch 'input
        (cl-letf (((symbol-function 'add-hook) (lambda (&rest _) (throw 'input t))))
          (jai-ts-mode-cache-store nil 'interrupted)))
      (jai-ts-mode-cache-store "M" 'complete)
      (should (equal jai-ts-mode-index--snapshots '(("M" . complete)))))))

(provide 'jai-ts-mode-cache-test)
