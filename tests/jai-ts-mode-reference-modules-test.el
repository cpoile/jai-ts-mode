;;; jai-ts-mode-reference-modules-test.el --- Repeated module imports -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-index-test)
(require 'jai-ts-mode-references)

(ert-deftest jai-ts-mode-references-module-overloads ()
  "Share formal type lookups while resolving each caller's own argument."
  (jai-ts-mode-test-project
      '(("modules/Lib/first.jai" . "pick :: (x: Selected) {} #scope_file Selected :: Item;")
        ("modules/Lib/second.jai" . "pick :: (x: Selected) {} #scope_file Selected :: Other;")
        ("modules/Lib/module.jai" . "#load \"first.jai\"; #load \"second.jai\";
Item :: struct {} Other :: struct {} Third :: struct {}")
        ("a.jai" . "#import \"Lib\"; f :: (v: Item) { pick(v); }")
        ("b.jai" . "#import \"Lib\"; f :: (v: Other) { pick(v); }"))
    (let ((jai-ts-mode-reference-scope 'project)
          (declaring-file buffer-file-name)
          (build (symbol-function 'jai-ts-mode-index--dependencies))
          (count 0))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                ((symbol-function 'project-files) (lambda (&rest _) '("a.jai" "b.jai")))
                ((symbol-function 'jai-ts-mode-index--dependencies)
                 (lambda (ns &rest args)
                   (when (and (eq (car-safe ns) 'inside) (equal (nth 2 ns) declaring-file))
                     (cl-incf count))
                   (apply build ns args))))
        (cl-flet ((callers ()
                    (mapcar (lambda (x) (file-name-nondirectory
                                         (xref-file-location-file (xref-item-location x))))
                            (xref-backend-references 'jai-ts-mode "pick"))))
          (should (equal (callers) '("a.jai")))
          (should (= count 1))
          ;; The two signatures refer to different file-private aliases.
          (with-current-buffer (find-file-noselect (expand-file-name "modules/Lib/second.jai" root))
            (goto-char 1) (search-forward "Selected :: Other") (replace-match "Selected :: Third"))
          ;; Neither formal matches Other now.  The resolver keeps both candidates.
          (should (equal (callers) '("a.jai" "b.jai")))
          (should (= count 2))
          (with-current-buffer (find-file-noselect (expand-file-name "b.jai" root))
            (goto-char 1) (search-forward "Other") (replace-match "Third"))
          (should (equal (callers) '("a.jai")))
          (should (= count 3)))))))

(ert-deftest jai-ts-mode-references-forward-load-observations ()
  "A second application sharing a graph must still track missing loads."
  (jai-ts-mode-test-project
      '(("lib.jai" . "#load \"child.jai\"; #load \"absent.jai\";")
        ("child.jai" . "Thing :: struct {}"))
    (let ((jai-ts-mode-index--buffers (jai-ts-mode-index--buffer-table))
          (jai-ts-mode-index--module-closures (make-hash-table :test #'equal))
          (jai-ts-mode-index--observed (make-hash-table :test #'equal)))
      (let ((graph (jai-ts-mode-index--module-closure buffer-file-name)))
        (clrhash jai-ts-mode-index--observed)
        (should (eq graph (jai-ts-mode-index--module-closure buffer-file-name)))
        (should (equal (gethash (expand-file-name "child.jai") jai-ts-mode-index--observed)
                       (jai-ts-mode-index--version (expand-file-name "child.jai"))))
        (should (jai-ts-mode-references--fresh-p jai-ts-mode-index--observed))
        (write-region "New :: struct {}" nil "absent.jai" nil 'silent)
        (should-not (jai-ts-mode-references--fresh-p jai-ts-mode-index--observed))))))

(provide 'jai-ts-mode-reference-modules-test)
;;; jai-ts-mode-reference-modules-test.el ends here
