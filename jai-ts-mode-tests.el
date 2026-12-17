;;; jai-ts-mode-tests.el --- Jai parser integration tests -*- lexical-binding: t -*-

(require 'ert)
(require 'compile)
(require 'jai-ts-mode)

(ert-deftest jai-ts-mode-literal-and-macro-faces ()
  (with-temp-buffer
    (insert "f :: (cs := #scope_caller) #expand {
    data = { items = [register(x), register(y)] };
    defer,scope(cs) cleanup();
    if done return,invoker;
    return,macro_constant cs;
}")
    (jai-ts-mode)
    (font-lock-ensure)
    (should-not (treesit-node-check (treesit-buffer-root-node) 'has-error))
    (goto-char (point-min))
    (dolist (pair '(("#scope_caller" . font-lock-preprocessor-face)
                    ("[" . font-lock-punctuation-face)
                    ("register" . font-lock-function-call-face)
                    ("register" . font-lock-function-call-face)
                    ("scope" . font-lock-keyword-face)
                    ("cleanup" . font-lock-function-call-face)
                    ("invoker" . font-lock-keyword-face)
                    ("macro_constant" . font-lock-keyword-face)))
      (search-forward (car pair))
      (should (eq (get-text-property (1- (point)) 'face) (cdr pair))))))

;;; jai-ts-mode-tests.el ends here
