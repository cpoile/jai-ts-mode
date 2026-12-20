;;; jai-ts-mode-type-info-test.el --- Compile-time reflection -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-targets-test)
(require 'jai-ts-mode-completion-test)

(defconst jai-ts-mode-type-info-preload
  "Type_Info :: struct { runtime_size: s64; }
Type_Info_Struct :: struct { using #as info: Type_Info; members: []Member; }
Member :: struct { name: string; type: *Type_Info; offset_in_bytes: s64; }
Type_Info_Enum :: struct { using #as info: Type_Info; names: []string; }
Type_Info_Integer :: struct { using #as info: Type_Info; signed: bool; }")

(ert-deftest jai-ts-mode-type-info-run ()
  "Reflect a declared struct through a #run local and implicit member iterator."
  (jai-ts-mode-test-project
      `(("app.jai" . "Record :: struct {}
Type_Info_Struct :: struct { wrong: int; }
Type_Info :: struct { wrong: int; }
#run {
    info := type_info(Record);
    for info.|members {
        it.|offset_in_bytes;
        it.type.|runtime_size;
    }
    info.runtime_size;
}")
        ("sdk/modules/Preload.jai" . ,jai-ts-mode-type-info-preload))
    (should (equal (sort (jai-ts-mode-test-candidates) #'string<) '("info" "members" "runtime_size")))
    (should (equal (sort (jai-ts-mode-test-candidates) #'string<) '("name" "offset_in_bytes" "type")))
    (should (equal (jai-ts-mode-test-candidates) '("runtime_size")))
    (goto-char 1)
    (let ((jai-ts-mode-reference-scope 'application))
      (dolist (pair '(("members" 2) ("offset_in_bytes" 3) ("runtime_size" 1) ("runtime_size" 1)))
        (search-forward (car pair))
        (let ((defs (jai-ts-mode-test-targets (car pair))))
          (should (length= defs 1))
          (should (equal (caar defs) "Preload.jai"))
          (should (equal (cadar defs) (cadr pair)))))
      (should (length= (jai-ts-mode-test-targets "runtime_size" t) 2)))))

(ert-deftest jai-ts-mode-type-info-qualified ()
  (jai-ts-mode-test-project
      `(("app.jai" . "M :: #import \"Lib\";
main :: () {
    type_info(M.Outer.Nested).|members;
    type_info(M.Color).|names;
    type_info(u32).|signed;
}")
        ("modules/Lib.jai" . "Outer :: struct { Nested :: struct {} }
Color :: enum u8 { RED; }")
        ("sdk/modules/Preload.jai" . ,jai-ts-mode-type-info-preload))
    (dolist (name '("members" "names" "signed"))
      (should (member name (jai-ts-mode-test-candidates))))))

(ert-deftest jai-ts-mode-type-info-shadowing ()
  (dolist (source '("main :: () { type_info(Missing)"
                    "main :: (s: Item) { type_info(s)"
                    "main :: ($Item: Type) { type_info(Item)"
                    "main :: (Item: int) { type_info(Item)"
                    "main :: () { type_info(Item, Item)"
                    "main :: () { type_info(Item,, X)"
                    "main :: () { type_info(Item)[0][0]"
                    "main :: () { type_info := 1; type_info(Item)"
                    "#if FLAG { A :: struct {} } else { A :: enum { ONE; } } main :: () { type_info(A)"))
    (ert-info (source)
      (jai-ts-mode-test-project
          `(("app.jai" . ,(concat "Item :: struct {} " source ".| }"))
            ("sdk/modules/Preload.jai" . ,jai-ts-mode-type-info-preload))
        (should-not (jai-ts-mode-test-candidates)))))
  (jai-ts-mode-test-project
      `(("app.jai" . "Item :: struct { own: int; }
type_info :: (x: Type) -> Item {}
main :: () { type_info(Item).| }")
        ("sdk/modules/Preload.jai" . ,jai-ts-mode-type-info-preload))
    (should (equal (jai-ts-mode-test-candidates) '("own")))))

(provide 'jai-ts-mode-type-info-test)
;;; jai-ts-mode-type-info-test.el ends here
