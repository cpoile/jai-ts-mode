;;; benchmark-project.el --- Synthetic Jai game project -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT

(require 'cl-lib)
(require 'seq)

(defconst jai-ts-mode-bench--modules
  '(("Core")
    ("Geometry" "Core")
    ("Assets" "Core")
    ("Physics" "Geometry")
    ("Animation" "Geometry" "Assets")
    ("Audio" "Assets")
    ("Rendering" "Assets" "Geometry" "Animation")
    ("Navigation" "Geometry" "Physics")
    ("World" "Navigation" "Assets")
    ("Actors" "World" "Animation")
    ("Movement" "Physics" "Navigation")
    ("Gameplay" "Actors" "Movement" "Audio"))
  "Modules in dependency order, each followed by its public imports.")

(defun jai-ts-mode-bench--unit (file i files dependency)
  "Write 500 lines to FILE for unit I of FILES, calling DEPENDENCY."
  (with-temp-file file
    (dotimes (j 25)
      (let ((k (+ (* i 25) j)))
        (insert (format "Point_%d :: struct {
    x, y, z: float;
    velocity: float;
    flags: u32;
}

// Advance a simulated entity by one time step.
%s :: (delta: float, scale: float) -> float {
    state: Point_%d;
    state.velocity = %s;
    state.x += delta * state.velocity;
    if state.x > 100 {
        state.x = 0;
        state.flags = 1;
    }
    return state.x;
}

MAX_SPEED_%d :: 100.0;

" k (if (= (1+ k) (* files 25)) "sprint" (format "advance_%d" k)) k
                (if dependency (format "advance_%d(delta, scale)" (* 25 dependency)) "scale")
                k))))))

(defun jai-ts-mode-bench--generate (root files)
  "Write FILES units under fresh ROOT, plus module and group loaders."
  (let* ((default-directory (file-name-as-directory root))
         (modules (seq-take jai-ts-mode-bench--modules files))
         (count (length modules))
         (starts (make-hash-table :test #'equal))
         (roots (mapcar #'car modules)))
    (cl-loop for (name . imports) in modules
             for n from 0
             for first = (/ (* n files) count)
             for end = (/ (* (1+ n) files) count)
             for dir = (format "modules/%s/" name)
             do
             (puthash name first starts)
             (make-directory (concat dir "systems") t)
             (with-temp-file (concat dir "module.jai")
               (insert "#scope_export\n")
               (dolist (dep imports)
                 (setq roots (delete dep roots))
                 (insert (format "#import \"%s\";\n" dep)))
               (cl-loop for group from first below end by 10
                        for loader = (format "systems/group_%d.jai" group)
                        do
                        (insert (format "#load \"%s\";\n" loader))
                        (with-temp-file (concat dir loader)
                          (cl-loop for i from group below (min (+ group 10) end)
                                   for unit = (format "unit_%d.jai" i)
                                   do
                                   (insert (format "#load \"%s\";\n" unit))
                                   (jai-ts-mode-bench--unit
                                    (concat dir "systems/" unit) i files
                                    (if (> i group) (1- i) (gethash (car imports) starts))))
                          (insert "#scope_file\ngroup_id :: " (number-to-string group) ";\n")))))
    ;; Only import top-level modules. Shared dependencies arrive through
    ;; multiple paths, so duplicate exports are observable at the call site.
    (with-temp-file "main.jai"
      (insert "main :: () { p : Point_0; sprint(p.x, 1.0); }\n")
      (dolist (name roots)
        (insert (format "#import \"%s\";\n" name)))
      (insert (format "Sim :: #import,dir \"modules/%s\";\n" (car (last roots)))
              "step :: () { Sim.sprint(0.5, 1.0); }\n"))))

(provide 'benchmark-project)
;;; benchmark-project.el ends here
