;;; jai-ts-mode-nominal-test.el --- Struct overload selection -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-eldoc-test)
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-nominal-source
  "Item :: struct { good: int; }
Box :: struct (T: Type) { value: T; }
Other :: struct { other: int; }
Alias :: Box(Item);
read :: (p: *Box) -> *p.T {}
read :: (p: *Other) -> Other {}
main :: (a: Alias, b: Box(Item), p: *Box(Item), o: Other) { ")

(ert-deftest jai-ts-mode-nominal-results ()
  (dolist (expr '("read(*a)" "read(*b)" "read((/* c */ *b))" "read(p)" "read(p = (*b))" "read(*o)"))
    (ert-info (expr)
      (jai-ts-mode-test-project
          `(("app.jai" . ,(concat jai-ts-mode-nominal-source expr ".| }")))
        (should (equal (jai-ts-mode-test-candidates)
                       (if (equal expr "read(*o)") '("other") '("good"))))))))

(ert-deftest jai-ts-mode-nominal-signature ()
  (let ((sig (jai-ts-mode-test-eldoc (concat jai-ts-mode-nominal-source "read(*b|); }"))))
    (should (string-match-p (regexp-quote "*Box") sig))
    (should-not (string-match-p "Other" sig))))

(ert-deftest jai-ts-mode-nominal-round-trip ()
  (jai-ts-mode-test-project
      `(("app.jai" . ,(concat jai-ts-mode-nominal-source "read(*b); read(*o); }")))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "read(*b") (backward-char 3)
      (should (equal (jai-ts-mode-test-targets "read") '(("app.jai" 5 0))))
      (goto-char 1) (search-forward "read ::") (backward-char 3)
      (should (length= (jai-ts-mode-test-targets "read" t) 1)))))

(ert-deftest jai-ts-mode-nominal-field-round-trip ()
  "Only the matching overload sees direct, promoted and inferred fields."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Tables\"; #import \"Locks\";
State :: struct { mutex: Mutex; table: Table(int); }
New :: ($T: Type) -> *T {}
run :: (using s: *State) {
    u := New(State);
    init(*u.mutex);
    init(*s.table);
    init(*mutex);
    init(*table);
}")
        ("modules/Tables.jai" . "Table :: struct (K: Type) {}\ninit :: (using t: *Table) {}")
        ("modules/Locks.jai" . "Mutex :: struct {}\ninit :: (m: *Mutex) {}"))
    (let ((jai-ts-mode-reference-scope 'project))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                ((symbol-function 'project-files) (lambda (&rest _) '("app.jai"))))
        (dolist (file '("Locks.jai" "Tables.jai" "Locks.jai" "Tables.jai"))
          (search-forward "init(") (backward-char)
          (should (equal (jai-ts-mode-test-targets "init") (list (list file 2 0)))))
        (with-current-buffer (find-file-noselect "modules/Tables.jai")
          (jai-ts-mode)
          (search-forward "init")
          (should (equal (jai-ts-mode-test-targets "init" t)
                         '(("app.jai" 7 4) ("app.jai" 9 4)))))))))

(ert-deftest jai-ts-mode-nominal-field-scopes ()
  "Resolve field types in their defining module, respecting nested shadowing."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"M\";
Item :: struct {}
pick :: (p: *Item) {}
pick :: (p: *M.Item) {}
main :: (s: M.State, bad: M.Unknown) { pick(*s.field); pick(*bad.field); }")
        ("modules/M.jai" . "Item :: struct {}
State :: struct { field: Item; }
Unknown :: struct (Item: Type) { field: Item; }"))
    (search-forward "pick(") (backward-char)
    (should (equal (jai-ts-mode-test-targets "pick") '(("app.jai" 4 0))))
    (search-forward "pick(") (backward-char)
    (should (length= (jai-ts-mode-test-targets "pick") 2))))

(ert-deftest jai-ts-mode-nominal-application-and-import ()
  "An application overload must not hide a matching imported procedure."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\";
Owner :: struct { items: Table(int); }
deinit :: (using owner: *Owner) {
    deinit(*items);
    deinit(*owner.items);
}
main :: (o: *Owner) { deinit(o); }
helper :: () { deinit :: (v: *Table) {} t: Table(int); deinit(*t); }")
        ("modules/Lib.jai" . "Table :: struct (K: Type) {}\ndeinit :: (t: *Table) {}"))
    (let ((jai-ts-mode-reference-scope 'project))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (cons 'transient root)))
                ((symbol-function 'project-files) (lambda (&rest _) '("app.jai" "modules/Lib.jai"))))
        (search-forward "deinit")
        (should (equal (jai-ts-mode-test-targets "deinit" t) '(("app.jai" 7 22))))
        (dotimes (_ 2)
          (search-forward "deinit")
          (should (equal (jai-ts-mode-test-targets "deinit") '(("Lib.jai" 2 0)))))
        (with-current-buffer (find-file-noselect "modules/Lib.jai")
          (jai-ts-mode)
          (search-forward "deinit")
          (should (equal (jai-ts-mode-test-targets "deinit" t)
                         '(("app.jai" 4 4) ("app.jai" 5 4)))))))))

(ert-deftest jai-ts-mode-nominal-shared-call-only ()
  "A non-call reference still belongs to the application declaration."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\";\nf :: () {}\nmain :: () { cb := f; f(1); f(); }")
        ("modules/Lib.jai" . "f :: (x: int) {}"))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward "cb := f")
      (should (equal (jai-ts-mode-test-targets "f") '(("app.jai" 2 0))))
      (search-forward "f(") (backward-char)
      (should (equal (jai-ts-mode-test-targets "f" t) '(("app.jai" 3 22)))))))

(ert-deftest jai-ts-mode-nominal-overloaded-result ()
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\"; Here :: struct { value: int; }
f :: () -> Here {} main :: () { f().| }")
        ("modules/Lib.jai" . "Other :: struct { other: int; } f :: (x: int) -> Other {}"))
    (should (equal (jai-ts-mode-test-candidates) '("value")))))

(ert-deftest jai-ts-mode-nominal-call-arity ()
  "Complete calls exclude missing required arguments and allow defaults."
  (jai-ts-mode-test-project
      '(("app.jai" . "#import \"Lib\";
init :: () {}
main :: (t: Table) { init(); init(*t); init(*t, 4); }")
        ("modules/Lib.jai" . "Table :: struct {}\ninit :: (t: *Table, n := 0) {}"))
    (search-forward "init(") (backward-char)
    (should (equal (jai-ts-mode-test-targets "init") '(("app.jai" 2 0))))
    (dotimes (_ 2)
      (search-forward "init(") (backward-char)
      (should (equal (jai-ts-mode-test-targets "init") '(("Lib.jai" 2 0)))))))

(ert-deftest jai-ts-mode-nominal-module-identity ()
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: #import \"A\"; B :: #import \"B\";
pick :: (x: A.Item) -> A.Item {}
pick :: (x: B.Item) -> B.Item {}
main :: (x: B.Item) { pick(x).| }")
        ("modules/A.jai" . "Item :: struct { wrong: int; }")
        ("modules/B.jai" . "Item :: struct { right: int; }"))
    (should (equal (jai-ts-mode-test-candidates) '("right")))))

(ert-deftest jai-ts-mode-nominal-uncertain ()
  (dolist (arg '("unknown" "*missing" "b" "**b" "make()"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat jai-ts-mode-nominal-source "read(" arg "); }")))
      (search-forward "read(") (backward-char)
      (should (length= (jai-ts-mode-test-targets "read") 2))))
  (dolist (type '("$T" "Missing" "Box(int)" "Alias"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "Box :: struct (E: Type) {} Alias :: Box(bool);
f :: (x: Box) {} f :: (x: " type ") {} main :: (x: Box(int)) { f(x); }")))
      (search-forward "f(") (backward-char)
      (should (length= (jai-ts-mode-test-targets "f") 2)))))

(ert-deftest jai-ts-mode-nominal-conflicting-arguments ()
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct {} B :: struct {}
pick :: (a: A, b: B) {} pick :: (a: B, b: A) {}
main :: (x: A) { pick(x, x); }"))
    (search-forward "pick(") (backward-char)
    (should (length= (jai-ts-mode-test-targets "pick") 2))))

(ert-deftest jai-ts-mode-nominal-shadowing ()
  (dolist (source '("T :: struct {} A :: struct {}
f :: (x: A, y: A) {} f :: (x: $T, y: T) {} main :: (a: A) { f(a,a); }"
                    "T :: struct {} A :: struct {}
f :: (x: T) {} f :: (x: A) {} Box :: struct (T: Type) { main :: (x: T) { f(x); } }"
                    "A :: struct {} B :: struct {}
f :: (x: A) {} f :: (x: B) {} main :: () { Alias :: A; f(Alias); }"))
    (jai-ts-mode-test-project `(("app.jai" . ,source))
      (search-forward "f(") (backward-char)
      (should (length= (jai-ts-mode-test-targets "f") 2)))))

(ert-deftest jai-ts-mode-nominal-imported-procedure ()
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Lib\"; A :: struct {} B :: struct {}
main :: (x: M.A, local: A) { M.f(*x); M.f(*local); }")
        ("modules/Lib.jai" . "A :: struct {} B :: struct {}
f :: (x: *A) {}
f :: (x: *B) {}"))
    (search-forward "M.f")
    (should (equal (jai-ts-mode-test-targets "f") '(("Lib.jai" 2 0))))
    (search-forward "M.f")
    (should (length= (jai-ts-mode-test-targets "f") 2))))

(ert-deftest jai-ts-mode-nominal-shared-views ()
  (jai-ts-mode-test-project
      '(("app.jai" . "A :: struct {} B :: struct {} C :: struct {} D :: struct {}
f :: (a: A) {} f :: (b: B) {} f :: (c: C) {} f :: (d: D) {}
main :: (x: A) { f(x); }"))
    (search-forward "f(") (backward-char)
    (let ((original (symbol-function 'jai-ts-mode-index-view)) (calls 0))
      (cl-letf (((symbol-function 'jai-ts-mode-index-view)
                 (lambda (&rest args) (cl-incf calls) (apply original args))))
        (should (length= (jai-ts-mode-test-targets "f") 1))
        (should (<= calls 2))))))

(provide 'jai-ts-mode-nominal-test)
;;; jai-ts-mode-nominal-test.el ends here
