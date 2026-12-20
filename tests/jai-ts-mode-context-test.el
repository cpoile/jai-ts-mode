;;; jai-ts-mode-context-test.el --- Context-dependent enum literals -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-context-enum-completion ()
  (dolist (source '("a: Color : .Red; a == .|;" "v: Color = .|" "v: Color : .|;" "c = .|" "c = .|;"
                    "c = /* comment */ .|" "c == .|;" "c != .|"
                    "s.color = .|;" "return .|;" "return .|"))
    (with-temp-buffer
      (insert "Color :: enum { Red; Green :: 2; } S :: struct { color: Color; }
f :: (c: Color, s: S) -> Color { " source " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source)
        (should (equal (sort (jai-ts-mode-test-candidates) #'string<) '("Green" "Red"))))))
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Colors\"; Color :: enum { Really; }
f :: () { c: M.Color; c = .Re|; }")
        ("modules/Colors.jai" . "Color :: enum { Red; Green; }"))
    (should (equal (jai-ts-mode-test-candidates) '("Red")))))

(ert-deftest jai-ts-mode-context-enum-rejects-unrelated-types ()
  (dolist (source '("v: S = .|;" "s = .|;" "v := .|;" "v: Missing = .|;"
                    "v: *Color = .|;" "ptr = .|;" "global_ptr = .|;" "s.ptr = .|;"
                    "call(c = .|);" "{ c: int; c = .|; }"))
    (with-temp-buffer
      (insert "Color :: enum { Red; } Red :: 1; global_ptr: *Color;
S :: struct { Red :: 2; ptr: *Color; }
f :: (c: Color, s: S, ptr: *Color) { " source " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should-not (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-context-enum-incomplete-statements ()
  (dolist (source '("c = .|; print(c); }" "v: Color = .|; print(c); }"
                    "return .|; print(c); }" "if (c == .|" "print(c != .|"
                    "return .|" "tmp := 0; return .|"))
    (with-temp-buffer
      (insert "Color :: enum { Red; } f :: (c: Color) -> Color { " source)
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should (equal (jai-ts-mode-test-candidates) '("Red"))))))
  (with-temp-buffer
    (insert "Color :: enum { Red; } f :: (c: Color) { call(c = .|")
    (delay-mode-hooks (jai-ts-mode))
    (should-not (jai-ts-mode-test-candidates))))

(ert-deftest jai-ts-mode-context-enum-navigation ()
  (jai-ts-mode-test-project
      '(("app.jai" . "Red :: 1;
Color :: enum { Red; }
Other :: enum { Red; }
f :: (Red: int, o: Other) -> Color {
    c: Color = .Red;
    c = .Red;
    o = .Red;
    print(Red);
    return .Red;
}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (goto-char 1)
      (search-forward "Color = .Red")
      (let ((defs (xref-backend-definitions 'jai-ts-mode "Red")))
        (should (length= defs 1))
        (should (= 2 (xref-file-location-line (xref-item-location (car defs))))))
      (let ((refs (xref-backend-references 'jai-ts-mode "Red")))
        (should (equal '(5 6 9)
                       (mapcar (lambda (r) (xref-file-location-line (xref-item-location r))) refs)))))))

(ert-deftest jai-ts-mode-context-enum-argument-and-container ()
  "Keep the same expectation for a bare dot, a prefix, or a complete name."
  (dolist (source '("send(1, .|);" "send(1, .R|);" "send(1, color = .|);"
                    "if c == { case .|; }" "if .R| == c {}"
                    "x := Color.[.R|];" "x := cast(Color) .R|;"
                    "x := S.{ color = .R| };" "x: S = .{ color = .R| };"
                    "if c & .R| {}" "x := Color.Red & .R|;"
                    "x :: Color.Red; if x == .R| {}"))
    (with-temp-buffer
      (insert "Color :: enum_flags { Red; } S :: struct { color: Color; }
send :: (n: int, color: Color) {} f :: (c: Color) { " source " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should (equal (jai-ts-mode-test-candidates) '("Red")))))))

(ert-deftest jai-ts-mode-context-enum-no-cross-signature-guesses ()
  (dolist (source '("send(.R|);" "draw(Other, .R|);" "set(o, .R|);" "obj.choose(.R|);"
                    "if c == { case .Red; .R|; }" "ptr(.R|);" "bad(unknown = .R|);"))
    (with-temp-buffer
      (insert "Color :: enum { Red; } Other :: enum { Rose; }
Thing :: struct { Nested :: enum { Red; } }
send :: (x: Color) {} send :: (x: Other) {}
draw :: ($Thing: Type, x: Thing.Nested) {} set :: (Thing: Other, x: Thing.Nested) {}
S :: struct { #if true { choose :: (x: Color) {} } Color :: enum { Rose; } }
ptr :: (x: *Color) {} bad :: (x: Color) {}
f :: (c: Color, o: Other, obj: S) { " source " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should-not (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-context-enum-source-scope ()
  "Use the defining file for parameter and inferred field types."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Colors\";
Color :: enum { Red; }
f :: (s: M.S) {
    M.send(.Red);
    M.send(color = .Red);
    if s.color == { case .Red; }
    if s.color == .Red {}
}")
        ("modules/Colors.jai" . "Color :: enum { Red; }
S :: struct { color := Color.Red; }
send :: (color: Color = .Red) {}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (goto-char 1)
      (dotimes (_ 4)
        (search-forward ".Red")
        (should (equal (jai-ts-mode-test-targets "Red") '(("Colors.jai" 1 16)))))
      (should (equal (jai-ts-mode-test-targets "Red" t)
                     '(("app.jai" 4 12) ("app.jai" 5 20) ("app.jai" 6 26) ("app.jai" 7 19))))
      (with-current-buffer (find-file-noselect (expand-file-name "modules/Colors.jai" root))
        (goto-char (point-max))
        (search-backward "Red")
        (should (equal (jai-ts-mode-test-targets "Red") '(("Colors.jai" 1 16))))))))

(ert-deftest jai-ts-mode-context-enum-generic-and-default ()
  "Use caller scope for explicit types and callee scope for defaults."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Zones\";
Zone :: enum { Caller; }
Ptr :: *Zone;
f :: () {
    M.show(.|);
    M.take(Zone, .|);
    M.take(*Zone, .|);
    M.take(Ptr, .|);
    M.fake(.|);
    M.choose(.|);
    z: Zone; M.shadow(z, .|);
}")
        ("modules/Zones.jai" . "Zone :: enum { UTC; }
Other :: enum { UTC; }
T :: enum { UTC; }
shadow :: (x: $T, zone := T.UTC) {}
show :: (zone := Zone.UTC) { if zone == .| {} }
take :: ($T: Type, z: T) {}
fake :: (zone := Zone.MISSING) {}
choose :: (zone := Zone.UTC) {}
choose :: (zone := Other.UTC) {}"))
    (should (equal (jai-ts-mode-test-candidates) '("UTC")))
    (should (equal (jai-ts-mode-test-candidates) '("Caller")))
    (dotimes (_ 5) (should-not (jai-ts-mode-test-candidates)))
    (with-current-buffer (find-file-noselect (expand-file-name "modules/Zones.jai" root))
      (jai-ts-mode)
      (should (equal (jai-ts-mode-test-candidates) '("UTC"))))))

(ert-deftest jai-ts-mode-context-pointer-alias ()
  "Implicit dereference is allowed for member access but not enum values."
  (with-temp-buffer
    (insert "Color :: enum { Red; }
Ptr :: *Color; Alias :: Ptr;
take :: (arg: Alias) {}
f :: (ptr: Alias) { ptr.R|; ptr = .R|; take(.R|); ptr.R|; }")
    (delay-mode-hooks (jai-ts-mode))
    (let ((jai-ts-mode-types--memo (make-hash-table :test #'equal)))
      (should (equal (jai-ts-mode-test-candidates) '("Red")))
      (should-not (jai-ts-mode-test-candidates))
      (should-not (jai-ts-mode-test-candidates))
      (should (equal (jai-ts-mode-test-candidates) '("Red"))))))

(ert-deftest jai-ts-mode-context-pointer-qualifier ()
  "Dereference a qualifier, preserving pointer depth of its selected type."
  (pcase-dolist (`(,source . ,expected)
                 '(("x: s.Shade = .|;" "GREEN") ("take(s.Shade, .|);" "GREEN")
                   ("y: b.T = .|;" "GLOBAL") ("using s; z: Shade = .|;" "GREEN")
                   ("x: Box(*Palette).T.Shade = .|;" "GREEN")
                   ("o: Outer(*Palette); o.shade = .|;" "GREEN")
                   ("o: Outer(*Palette); o.ptr = .|;")
                   ("x: Holder = .{tint = .|};" "GREEN")
                   ("using s; ptr: Ptr = .|;") ("sp: s.Ptr = .|;")
                   ("if make(Shade).val == .| {}") ("if value(Shade).val == .| {}" "GLOBAL")
                   ("if ptr(Shade) == .| {}") ("v: Shade; if *v == .| {}")
                   ("q := p; if q == .| {}") ("if (p) == .| {}") ("if get() == .| {}")))
    (with-temp-buffer
      (insert "Shade :: enum { GLOBAL; }
Palette :: struct { Shade :: enum { GREEN; } Ptr :: *Shade; tint: Shade; }
Holder :: struct { using inner: *Palette; }
Outer :: struct ($T: Type) { shade: T.Shade; ptr: T.Ptr; }
Box :: struct(T: Type) { val: T; }
make :: ($T: Type) -> Box(*T) {}
value :: ($T: Type) -> Box(T) {}
get :: () -> *Shade {}
ptr :: ($T: Type) -> *T {}
take :: ($T: Type, value: T) {}
f :: (s: *Palette, b: *Box(Shade), p: *Shade) { " source " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (source) (should (equal (jai-ts-mode-test-candidates) expected))))))

(provide 'jai-ts-mode-context-test)
;;; jai-ts-mode-context-test.el ends here
