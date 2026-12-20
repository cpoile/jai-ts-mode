;;; jai-ts-mode-compiler-values-test.el --- SDK-backed values -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-compiler-values--sdk
  '(("sdk/modules/Preload.jai" . "Operating_System_Tag :: enum { NORTH; SOUTH; }
CPU_Tag :: enum { ALPHA; BETA; }")
    ("sdk/modules/Runtime_Support.jai" . "Context_Base :: struct { storage: *State; }
State :: struct { runtime: int; }")))

(ert-deftest jai-ts-mode-compiler-values-platforms ()
  "Use all SDK tags, including hypothetical targets, in comparisons and cases."
  (jai-ts-mode-test-project
      (cons '("app.jai" . "Operating_System_Tag :: enum { FAKE; }
CPU_Tag :: enum { OTHER; }
#if OS == .NORTH { }
f :: () { if CPU == { case .BETA; } if .SOUTH != OS {} }")
            jai-ts-mode-compiler-values--sdk)
    (let ((jai-ts-mode-reference-scope 'application))
      (pcase-dolist (`(,name ,line ,tags)
                     '(("NORTH" 1 ("NORTH" "SOUTH"))
                       ("BETA" 2 ("ALPHA" "BETA"))
                       ("SOUTH" 1 ("NORTH" "SOUTH"))))
        (search-forward (concat "." name))
        (let ((defs (jai-ts-mode-test-targets name))
              (cap (jai-ts-mode-completion-at-point)))
          (should (length= defs 1))
          (should (equal (seq-take (car defs) 2) (list "Preload.jai" line)))
          (should (equal (sort (all-completions "" (nth 2 cap)) #'string<) tags)))))))

(ert-deftest jai-ts-mode-compiler-values-context ()
  "Resolve local and runtime fields in distinct scopes, including after edits."
  (jai-ts-mode-test-project
      (cons '("app.jai" . "State :: struct { app: int; }
Context_Base :: struct { wrong: int; }
// #add_context misleading: int;
dummy :: \"#add_context bogus: int;\";
#add_context extra: *State;
f :: () { context.storage.runtime; context.extra.app; context.extra; }")
            jai-ts-mode-compiler-values--sdk)
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "storage.runtime")
      (should (equal (jai-ts-mode-test-targets "runtime") '(("Runtime_Support.jai" 2 18))))
      (search-forward ".extra")
      (should (equal (jai-ts-mode-test-targets "extra") '(("app.jai" 5 13))))
      (should (length= (jai-ts-mode-test-targets "extra" t) 2))
      (search-forward ".app")
      (should (equal (jai-ts-mode-test-targets "app") '(("app.jai" 1 18))))
      (dolist (extra '("extra" "renamed"))
        (goto-char 1) (search-forward "#add_context extra")
        (replace-match (concat "#add_context " extra))
        (search-forward "context.st")
        (should (equal (sort (all-completions "" (nth 2 (jai-ts-mode-completion-at-point))) #'string<)
                       (list extra "storage")))))))

(ert-deftest jai-ts-mode-compiler-values-shadowing ()
  "Ordinary bindings, even unresolved ones, take precedence over SDK values."
  (dolist (expr '("if OS == .|" "if CPU == .|" "context.|"))
    (jai-ts-mode-test-project
        (cons (cons "app.jai" (concat "OS :: missing;
f :: (CPU: Unknown, context: Unknown) { " expr "; }"))
              jai-ts-mode-compiler-values--sdk)
      (should-not (jai-ts-mode-test-candidates))))
  (jai-ts-mode-test-project
      '(("app.jai" . "Operating_System_Tag :: enum { WRONG; }
#add_context local_field: int;
f :: () { if OS == .| {} context.| }"))
    (should-not (jai-ts-mode-test-candidates))
    (should (equal (jai-ts-mode-test-candidates) '("local_field")))))

(provide 'jai-ts-mode-compiler-values-test)
;;; jai-ts-mode-compiler-values-test.el ends here
