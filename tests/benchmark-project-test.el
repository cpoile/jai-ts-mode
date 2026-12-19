;;; benchmark-project-test.el --- Check the synthetic import graph -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'ert)
(require 'benchmark-project)
(require 'jai-ts-mode)
(require 'jai-ts-mode-xref)

(ert-deftest jai-ts-mode-benchmark-graph ()
  (let* ((root (file-name-as-directory (make-temp-file "jai-graph-" t)))
         (default-directory root)
         (jai-ts-mode-jai-directory root)
         (jai-ts-mode-module-path nil)
         (jai-ts-mode-index--files (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (jai-ts-mode-bench--generate root 12)
          (with-temp-buffer
            (insert-file-contents "main.jai")
            (setq buffer-file-name (expand-file-name "main.jai"))
            (delay-mode-hooks (jai-ts-mode))
            (let ((visible (jai-ts-mode-index-visible)))
              ;; One unit and one group loader per module, plus main.
              (should (= 37 (hash-table-count jai-ts-mode-index--files)))
              (should (length= (gethash "Point_0" visible) 1))
              (should-not (gethash "group_id" visible)))
            (goto-char (point-min))
            (dolist (call '("sprint(" "Sim.sprint("))
              (search-forward call)
              (backward-char 2)
              (let ((hits (xref-backend-definitions 'jai-ts-mode "sprint")))
                (should (length= hits 1))
                (should (equal (expand-file-name "modules/Gameplay/systems/unit_11.jai")
                               (xref-file-location-file (xref-item-location (car hits)))))))))
      (delete-directory root t))))

(provide 'benchmark-project-test)
;;; benchmark-project-test.el ends here
