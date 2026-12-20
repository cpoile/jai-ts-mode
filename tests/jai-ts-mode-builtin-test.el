;;; jai-ts-mode-builtin-test.el --- Built-in container members -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-builtin-preload
  "Newstring :: struct { count: s64; data: *u8; }
Array_View_64 :: struct { count: s64; data: *u8; }
Resizable_Array :: struct { count: s64; data: *void; allocated: s64; allocator: Allocator; }
Allocator :: struct { proc: int; }")

(ert-deftest jai-ts-mode-builtin-layouts ()
  (dolist (expr '("s" "s2" "\"abc\"" "vs" "ps" "fixed" "a"))
    (ert-info (expr)
      (jai-ts-mode-test-project
          `(("app.jai" . ,(concat "Array_View_64 :: struct { wrong: int; }
Newstring :: struct { wrong: int; }
f :: (s: string, vs: []int, ps: *[]int, fixed: [4]int, a: [..] int) { s2 := \"x\"; " expr ".| }"))
            ("sdk/modules/Preload.jai" . ,jai-ts-mode-builtin-preload))
        (should (equal (sort (jai-ts-mode-test-candidates) #'string<)
                       (if (equal expr "a") '("allocated" "allocator" "count" "data")
                         '("count" "data"))))))))

(ert-deftest jai-ts-mode-builtin-element-scope ()
  (dolist (expr '("v.data[0]" "p.data[1]" "a.data" "a.data[1]" "pair.data[0][1]"
                  "promoted.data[0]" "twice(v).data[0].data[0]" "box.items.data[2]" "copy(v).data[0]" "made.data[0]" "a.allocator"))
    (ert-info (expr)
      (jai-ts-mode-test-project
          `(("app.jai" . ,(concat "M :: #import \"Lib\";
Item :: struct { good: int; }
Allocator :: struct { wrong: int; }
Container :: struct { using items: []Item; }
twice :: (a: []$T) -> [][]T {}
copy :: (a: []$T) -> []T {}
copy :: (a: []$T, n: int) -> []T {}
f :: (promoted: Container, v: []Item, a: [..] Item, p: *[]Item, pair: [2][3] Item, box: M.Box(Item)) {
  made := M.make(); " expr ".| }"))
            ("modules/Lib.jai" . "Box :: struct (E: Type) { items: [..] E; }
Item :: struct { other: int; }
make :: () -> []Item {}")
            ("sdk/modules/Preload.jai" . ,jai-ts-mode-builtin-preload))
        (should (equal (jai-ts-mode-test-candidates)
                       (cond ((equal expr "a.allocator") '("proc"))
                             ((equal expr "made.data[0]") '("other"))
                             (t '("good")))))))))

(ert-deftest jai-ts-mode-builtin-jumps ()
  (jai-ts-mode-test-project
      `(("app.jai" . "Item :: struct { ok: int; }
f :: (s: string, a: [..] Item, v: []Item) {
  s.count; v.count; a.allocated; a.data[0].ok; v.data[0].ok;
}")
        ("sdk/modules/Preload.jai" . ,jai-ts-mode-builtin-preload))
    (pcase-dolist (`(,text ,name ,line ,column)
                   '(("s.count" "count" 1 22) ("v.count" "count" 2 26)
                     ("a.allocated" "allocated" 3 53) ("a.data" "data" 3 40)))
      (search-forward text)
      (should (equal (jai-ts-mode-test-targets name) (list (list "Preload.jai" line column)))))
    (let ((jai-ts-mode-reference-scope 'application))
      (search-forward ".ok")
      (should (equal '(("app.jai" 1 17)) (jai-ts-mode-test-targets "ok")))
      (should (length= (jai-ts-mode-test-targets "ok" t) 2)))))

(ert-deftest jai-ts-mode-builtin-struct-pattern ()
  (dolist (expr '("items(b)[0]" "items(b).data[0]" "items(any)[0]" "items(any).data[0]"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "Item :: struct { ok: int; }
T :: struct { wrong: int; }
Box :: struct (U: Type) {}
items :: (b: Box($T)) -> []T {}
f :: (b: Box(Item), any: Box) { " expr ".| }"))
          ("sdk/modules/Preload.jai" . ,jai-ts-mode-builtin-preload))
      (should (equal (jai-ts-mode-test-candidates)
                     (unless (string-search "any" expr) '("ok")))))))

(ert-deftest jai-ts-mode-builtin-isolation ()
  (dolist (expr '("a.data[0][1]" "missing.data" "s.data" "a.data[0].bad" "a.unknown"))
    (jai-ts-mode-test-project
        `(("app.jai" . ,(concat "Item :: struct { ok: int; }
f :: (a: [..] Item, s: string) { " expr ".| }"))
          ("sdk/modules/Preload.jai" . ,jai-ts-mode-builtin-preload))
      (should-not (jai-ts-mode-test-candidates))))
  (jai-ts-mode-test-project
      '(("app.jai" . "Array_View_64 :: struct { wrong: int; } f :: (a: []int) { a.| }"))
    (should-not (jai-ts-mode-test-candidates))))

(provide 'jai-ts-mode-builtin-test)
;;; jai-ts-mode-builtin-test.el ends here
