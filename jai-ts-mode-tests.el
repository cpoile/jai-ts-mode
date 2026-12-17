;;; jai-ts-mode-tests.el --- Jai parser integration tests -*- lexical-binding: t -*-

(require 'ert)
(require 'jai-ts-mode)

(defun jai-ts-mode-tests--check-faces (pairs)
  "Check that the buffer parses and each token in PAIRS has its expected face."
  (jai-ts-mode)
  (font-lock-ensure)
  (should-not (treesit-node-check (treesit-buffer-root-node) 'has-error))
  (goto-char (point-min))
  (dolist (pair pairs)
    (search-forward (car pair))
    (should (eq (get-text-property (1- (point)) 'face) (cdr pair)))))

(ert-deftest jai-ts-mode-literal-and-macro-faces ()
  (with-temp-buffer
    (insert "f :: (cs := #scope_caller) #expand {
    data = { items = [register(x), register(y)] };
    push_context,defer_pop(cs) remap_context();
    defer,scope(cs) cleanup();
    if done return,invoker;
    return,macro_constant cs;
}")
    (jai-ts-mode-tests--check-faces
     '(("#scope_caller" . font-lock-preprocessor-face)
       ("[" . font-lock-punctuation-face)
       ("register" . font-lock-function-call-face)
       ("register" . font-lock-function-call-face)
       ("defer_pop" . font-lock-keyword-face)
       ("remap_context" . font-lock-function-call-face)
       ("scope" . font-lock-keyword-face)
       ("cleanup" . font-lock-function-call-face)
       ("invoker" . font-lock-keyword-face)
       ("macro_constant" . font-lock-keyword-face)))))

(ert-deftest jai-ts-mode-declaration-faces ()
  (with-temp-buffer
    (insert "V :: struct { x: float; #overlay (x) using xy: Vector2; }
f :: (x: $T/.[string, u8],) { push_context { y := cast(u8, x); } }
s :: #string,\\% END
hello
END
;")
    (jai-ts-mode-tests--check-faces
     '(("#overlay" . font-lock-preprocessor-face)
       ("using" . font-lock-keyword-face)
       ("push_context" . font-lock-keyword-face)
       ("cast" . font-lock-keyword-face)
       ("hello" . font-lock-string-face)))))

(ert-deftest jai-ts-mode-loop-and-callback-faces ()
  (with-temp-buffer
    (insert "#scope_module
f :: () {
    x := ifx ok { 1; } else { 2; }
    for *=pointer, <=reverse a visit(it);
    sort(a, (value: u64) -> u64 { return value; });
}")
    (jai-ts-mode-tests--check-faces
     '(("#scope_module" . font-lock-preprocessor-face)
       ("ifx" . font-lock-keyword-face)
       ("*=" . font-lock-operator-face)
       ("<=" . font-lock-operator-face)
       ("visit" . font-lock-function-call-face)
       ("sort" . font-lock-function-call-face)
       ("return" . font-lock-keyword-face)))))

(ert-deftest jai-ts-mode-using-faces ()
  (with-temp-buffer
    (insert "S :: struct { using,only(w) q: Quaternion; }
f :: (using,except(x,y) q: Quaternion) {
    if String.contains(old, \"revenue\") { skip(); }
    using,map(rename) procs;
}")
    (jai-ts-mode-tests--check-faces
     '(("using" . font-lock-keyword-face)
       ("only" . font-lock-keyword-face)
       ("using" . font-lock-keyword-face)
       ("except" . font-lock-keyword-face)
       ("contains" . font-lock-function-call-face)
       ("map" . font-lock-keyword-face)))))

;;; jai-ts-mode-tests.el ends here
