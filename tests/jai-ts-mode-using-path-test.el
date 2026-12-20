;;; jai-ts-mode-using-path-test.el --- Local using paths -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
(require 'jai-ts-mode-completion-test)
(require 'jai-ts-mode-targets-test)

(ert-deftest jai-ts-mode-using-path ()
  "Follow fields of lexical bindings and keep the declaration's scope."
  (pcase-dolist
      (`(,body ,expected)
       '(("using t.slider; foreground.|;" ("color"))
         ("using t.slider.foreground; col|;" ("color"))
         ("using,only(foreground) t.slider; fore|;" ("foreground"))
         ("using,except(foreground) t.slider; fore|;" nil)
         ("using t.slider; { t: Unknown; foreground.|; }" ("color"))
         ("using t.slider; foreground: Other; foreground.|;" ("other"))
         ("{ using t.slider; } fore|;" nil)
         ("fore|; using t.slider;" nil)
         ("using t.slider; using w.slider; fore|;" nil)
         ("using global.slider; fore|;" nil)
         ("using make().slider; fore|;" nil)
         ("using items[0].slider; fore|;" nil)))
    (with-temp-buffer
      (insert "Button :: struct { color: int; } Other :: struct { other: int; }
Slider :: struct { foreground: Button; } Theme :: struct { slider: Slider; }
global: Theme; make :: () -> Theme {}
f :: (t: *Theme, w: Theme, items: []Theme) { " body " }")
      (delay-mode-hooks (jai-ts-mode))
      (ert-info (body) (should (equal (jai-ts-mode-test-candidates) expected))))))

(ert-deftest jai-ts-mode-using-path-targets ()
  "Promoted fields and their members navigate to their defining module."
  (jai-ts-mode-test-project
      '(("app.jai" . "M :: #import \"Themes\";
foreground :: 1;
f :: (theme: *M.Theme) { using theme.slider; foreground.color; }")
        ("modules/Themes.jai" . "Theme :: struct { slider: Slider; }
Slider :: struct { foreground: Button; }
Button :: struct { color: int; }"))
    (search-forward "foreground.")
    (backward-char)
    (should (equal (jai-ts-mode-test-targets "foreground") '(("Themes.jai" 2 19))))
    (search-forward "color")
    (should (equal (jai-ts-mode-test-targets "color") '(("Themes.jai" 3 19))))))

(provide 'jai-ts-mode-using-path-test)
;;; jai-ts-mode-using-path-test.el ends here
