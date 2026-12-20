;;; jai-ts-mode-inline-enum-test.el --- Contextual anonymous enum literals -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(ert-deftest jai-ts-mode-inline-enum-fields ()
  "A direct enum and a wrapped enum can have distinct members of one name."
  (jai-ts-mode-test-project
      '(("app.jai" . "#load \"packet.jai\";
READY :: 1;
run :: (p: *Packet) {
    if p.kind == { case .READY; }
    if p.phase == .READY {}
    p.kind = .RE\\  ADY;
}")
        ("packet.jai" . "Packet :: struct {
    kind: enum u8 { READY; STOP; }
    phase: enum u32 { READY :: 1; DONE :: 2; };
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward ".READY")
      (should (equal (jai-ts-mode-test-targets "READY") '(("packet.jai" 2 20))))
      (should (equal (jai-ts-mode-test-targets "READY" t)
                     '(("app.jai" 4 25) ("app.jai" 6 14))))
      (search-forward ".READY")
      (should (equal (jai-ts-mode-test-targets "READY") '(("packet.jai" 3 22))))
      (should (equal (jai-ts-mode-test-targets "READY" t) '(("app.jai" 5 19))))
      (should-not (get-file-buffer (expand-file-name "packet.jai")))
      (with-current-buffer (find-file-noselect "packet.jai")
        (jai-ts-mode)
        (search-forward "READY")
        (should (equal (jai-ts-mode-test-targets "READY" t)
                       '(("app.jai" 4 25) ("app.jai" 6 14))))
        (search-forward "READY")
        (should (equal (jai-ts-mode-test-targets "READY" t) '(("app.jai" 5 19))))
        (goto-char 1) (insert "// unsaved\n"))
      (should (equal (jai-ts-mode-test-targets "READY") '(("packet.jai" 4 22)))))))

(ert-deftest jai-ts-mode-inline-enum-completion ()
  "Select only the declared anonymous enum, even on imported return values."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Events\";
run :: () {
    msg := wait_for_event();
    if msg.kind == { case .|READY; }
    if msg.phase == .|DONE {}
    flag: enum_flags u8 { A; B; };
    flag = .|A;
}")
        ("modules/Events.jai" . "Packet :: struct {
    kind: enum u8 { READY; STOP; }
    phase: enum u32 { READY :: 1; DONE :: 2; };
}
wait_for_event :: () -> *Packet {}"))
    (dolist (names '(("READY" "STOP") ("DONE" "READY") ("A" "B")))
      (should (equal (sort (jai-ts-mode-test-candidates) #'string<) names)))))

(ert-deftest jai-ts-mode-inline-enum-unknown ()
  "Do not pick a branch or look inside a pointer to find an enum."
  (dolist (field '("kind: *enum { MAYBE; };"
                   "#if FLAG { kind: enum { MAYBE; }; } else { kind: enum { NO; }; }"))
    (jai-ts-mode-test-project
        (list (cons "app.jai" (concat "Packet :: struct { " field " }
run :: (p: Packet) { if p.kind == .MAYBE {} }")))
      (search-forward ".MAYBE")
      (should-not (jai-ts-mode-test-targets "MAYBE")))))

(provide 'jai-ts-mode-inline-enum-test)
;;; jai-ts-mode-inline-enum-test.el ends here
