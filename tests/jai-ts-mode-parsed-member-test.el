;;; jai-ts-mode-parsed-member-test.el --- Qualified member completion -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-parsed-member-alignment ()
  "Use the actual receiver even with Gamepad-style alignment around the dot."
  (dolist (separator '(". " ".  " " /* pad */ . /* pad */ " ".\n    "))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "Pad :: struct { left_trigger: float; }
left_trigger :: 42;
run :: (g: Pad, left_trap: bool) { g" separator "left_t; }")))
      (search-forward "left_t;") (backward-char)
      (let* ((cap (jai-ts-mode-completion-at-point))
             (doc (plist-get (nthcdr 3 cap) :company-doc-buffer)))
        (should (equal (all-completions "left_t" (nth 2 cap)) '("left_trigger")))
        (insert "rigger")
        (should (equal (jai-ts-mode-test-targets "left_trigger") '(("app.jai" 1 16))))
        (should (string-match-p "left_trigger: float"
                                (with-current-buffer (funcall doc "left_trigger") (buffer-string))))))))

(ert-deftest jai-ts-mode-parsed-member-no-global-fallback ()
  (with-temp-buffer
    (insert "wrong :: 42; run :: () { missing. wro|; }")
    (jai-ts-mode)
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-parsed-member-gap ()
  (with-temp-buffer
    (insert "Pad :: struct { left_trigger: float; }
left_trap :: 1; run :: (g: Pad) { g. left\\ |; }")
    (jai-ts-mode)
    (should (equal (jai-ts-mode-test-candidates) '("left\\ _trigger")))))

(ert-deftest jai-ts-mode-parsed-member-flags ()
  "Both tools should follow the same flag expression, including its first term."
  (jai-ts-mode-test-project
      '(("app.jai" . "Direction :: enum_flags { WEST; EAST; }
run :: (d: Direction) -> Direction {
  d = .WEST | .EAST;
  d &= ~.EAST;
  return (.WEST | .EAST);
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "d = ")
      (dotimes (_ 5)
        (re-search-forward "\\.\\(WEST\\|EAST\\)")
        (let ((name (match-string 1)))
          (should (equal (jai-ts-mode-test-targets name)
                         (list (list "app.jai" 1 (if (equal name "WEST") 26 32)))))
          (should (test-completion name (nth 2 (jai-ts-mode-completion-at-point))))))
      (should (length= (jai-ts-mode-test-targets "EAST" t) 3)))))

(provide 'jai-ts-mode-parsed-member-test)
;;; jai-ts-mode-parsed-member-test.el ends here
