;;; jai-ts-mode-call.el --- Jai argument and overload analysis -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:
(require 'jai-ts-mode-index)

(defun jai-ts-mode-call--arguments (call &optional placeholder)
  "Read (NAME . EXPRESSION) pairs from CALL, ignoring comments.
Include PLACEHOLDER when completing an incomplete positional argument."
  (if (equal (treesit-node-type call) "index_expression")
      (list (cons nil (treesit-node-child-by-field-name call "object"))
            (cons nil (treesit-node-child-by-field-name call "index")))
    (when-let* ((args (jai-ts-mode-index-child call "assignment_parameters")))
      (cl-loop for arg in (treesit-node-children args)
               until (equal (treesit-node-type arg) ",,")
               when (or (and (treesit-node-check arg 'named) (not (treesit-node-check arg 'extra)))
                        (and placeholder (treesit-node-eq arg placeholder)))
               collect (if (equal (treesit-node-type arg) "field_initializer")
                           (cons (jai-ts-mode--identifier (treesit-node-child-by-field-name arg "name"))
                                 (treesit-node-child-by-field-name arg "value"))
                         (cons nil arg))))))

(defun jai-ts-mode-call--match (params args)
  "Map ARGS to PARAMS or return :invalid for unknown or repeated arguments.
A named argument sets the next positional slot.  A variadic parameter
continues consuming positional arguments until the next named argument."
  (let ((rest params) supplied)
    (catch 'invalid
      (pcase-dolist (`(,label . ,value) args)
        (when label (setq rest (memq (assoc label params) params)))
        (let ((param (car rest)))
          (when (or (not param) (not value) (and (not (jai-ts-mode-param-variadic-p param)) (assq param supplied)))
            (throw 'invalid :invalid))
          (push (cons param value) supplied)
          (unless (jai-ts-mode-param-variadic-p param) (pop rest))))
      (nreverse supplied))))

(defun jai-ts-mode-call--argument (params call param)
  "Read one non-variadic PARAM at CALL."
  (let ((matches (jai-ts-mode-call--match params (jai-ts-mode-call--arguments call))))
    (unless (or (jai-ts-mode-param-variadic-p param) (eq matches :invalid))
      (cdr (assq param matches)))))

(defun jai-ts-mode-call--known-type (node locals)
  "Return a simple argument type when known without compiler evaluation."
  (pcase (treesit-node-type node)
    ("boolean" "bool") ("string" "string")
    ("integer" 'integer) ("float" 'float)
    ((or "cast_expression" "struct_literal")
     (treesit-node-text (treesit-node-child-by-field-name node "type") t))
    ("identifier"
     (when-let* ((id (cdr (assoc (jai-ts-mode--identifier node) locals))))
       (treesit-node-text (treesit-node-child-by-field-name (treesit-node-parent id) "type") t)))))

(defun jai-ts-mode-call--compatible (actual expected)
  "Only discard known conflicts.  Preserve aliases and possible conversions."
  (let ((case-fold-search nil)
        (numeric (rx bos (or "int" "float" "float32" "float64"
                             (seq (any "us") (or "8" "16" "32" "64"))) eos)))
    (or (not actual) (not expected) (equal actual expected)
        (not (or (member expected '("string" "bool")) (string-match-p numeric expected)))
        (cond ((memq actual '(integer float)) (string-match-p numeric expected))
              ((member actual '("string" "bool")) nil)
              ((string-match-p numeric actual) (string-match-p numeric expected))
              (t t)))))

(defun jai-ts-mode-call--viable-p (params pairs locals check-arity)
  "Check matched PAIRS against PARAMS, including required slots if CHECK-ARITY."
  (and (not (eq pairs :invalid))
       (or (not check-arity)
           (cl-loop for p in params
                    always (or (jai-ts-mode-param-variadic-p p)
                               (jai-ts-mode-param-default p) (assq p pairs))))
       (cl-loop for (param . value) in pairs
                always (jai-ts-mode-call--compatible
                        (jai-ts-mode-call--known-type value locals) (jai-ts-mode-param-pattern param)))))

(declare-function jai-ts-mode-types-narrow "jai-ts-mode-types" (matches args locals call &optional selected))

(defun jai-ts-mode-call-filter (entries call locals &optional complete selected)
  "Verify all ENTRIES before narrowing overloads with known arguments.
Preserve SELECTED's namespace when comparing formal types.
For COMPLETE calls require non-default parameters.  Eldoc also needs
signatures whose remaining arguments the user has yet to enter."
  (when (jai-ts-mode-index-hydrate-entries entries t)
    (if (or (not (cdr entries)) (not (equal (treesit-node-type call) "call_expression"))
            ;; One #if branch may provide an alias to a callback instead
            ;; of a procedure. Its unknown signature cannot exclude it.
            (seq-some (lambda (e) (and (jai-ts-mode-index-branch e)
                                       (not (equal (jai-ts-mode-entry-kind e) "procedure_declaration"))))
                      entries)) entries
      (let* ((args (jai-ts-mode-call--arguments call))
             (check-arity (and complete (not (treesit-node-check call 'has-error))))
             (matches
              (cl-loop for entry in entries
                       for params = (jai-ts-mode-entry-parameters entry)
                       for pairs = (jai-ts-mode-call--match params args)
                       when (jai-ts-mode-call--viable-p params pairs locals check-arity)
                       collect (cons entry pairs))))
        (cond ((not matches) entries)
              ((and args (cdr matches))
               (require 'jai-ts-mode-types)
               (jai-ts-mode-types-narrow matches args locals call selected))
              (t (mapcar #'car matches)))))))

(defun jai-ts-mode-call--type-pattern (type)
  "Split TYPE into (NAME . WRAPPERS), one character per pointer or array."
  (let ((text (replace-regexp-in-string (rx (+ space)) "" type)))
    (when (string-match (rx bos (group (* (or "*" (seq "[" (* (not (any "]"))) "]"))))
                            (group (? "$") (+ (any alnum "_"))) eos)
                        text)
      (cons (match-string 2 text)
            (replace-regexp-in-string (rx "[" (* (not (any "]"))) "]") "a" (match-string 1 text))))))

(defun jai-ts-mode-call--binding (params name)
  "Find the parameter binding NAME and the depth of its type variable.
Use :type for explicit type arguments and :struct for struct patterns.
Return :unresolved for a shadowing variable with no supported binding."
  (let ((case-fold-search nil)
        (variable (rx "$" (* space) (literal name) (or eos (not (any alnum "_"))))))
    (cl-loop for param in params
             for type = (jai-ts-mode-param-pattern param)
             if (and (equal (jai-ts-mode-param-name param) name) (string-prefix-p "$" (jai-ts-mode-param-text param)))
             return (if (equal type "Type") (cons param :type) :unresolved)
             else if (and type (string-match-p variable type))
             return (let ((pattern (jai-ts-mode-call--type-pattern type)))
                      (cond ((equal (car pattern) (concat "$" name))
                             (cons param (length (cdr pattern))))
                            ((string-search "(" type) (cons param :struct))
                            (t :unresolved))))))

(defun jai-ts-mode-call-generic (entry call result indices &optional pointers-only)
  "Map a polymorphic RESULT to (ARGUMENT . SUBSCRIPTS) at CALL.
ARGUMENT is a type spelling for $T: Type, a struct pattern descriptor
for Box($T), or an expression node for a directly inferred type.
With POINTERS-ONLY, never count array subscripts as pointer indirections
or assume the operand satisfies a restriction.
Return nil for a concrete return (including an unconsumed array)
and :unresolved for a variable that cannot yield members.  Never look
up such a variable as a global."
  (when-let* ((result)
              (params (jai-ts-mode-entry-parameters entry))
              (pattern (jai-ts-mode-call--type-pattern result))
              (binding (jai-ts-mode-call--binding params (car pattern))))
    (let* ((wrappers (cdr pattern))
           (consumed (min (length wrappers) indices)))
      ;; The array itself has a concrete layout.  Bind its element later
      ;; when following .data, never by looking up a global named T.
      (unless (string-match-p "a" wrappers consumed)
        (or (and (consp binding)
                 (not (and pointers-only
                           (or (jai-ts-mode-param-bound (car binding))
                               (and (integerp (cdr binding))
                                    (string-search "[" (jai-ts-mode-param-pattern (car binding)))))))
                 ;; Multiple binders require unification, in either order.
                 (not (and (cdr params)
                           (jai-ts-mode-call--binding (remq (car binding) params) (car pattern))))
                 (when-let* ((value (jai-ts-mode-call--argument params call (car binding))))
                   (pcase (cdr binding)
                     (:type
                      (when-let* ((type (jai-ts-mode-index-type-argument value)))
                        (cons type (- indices consumed))))
                     (:struct
                      (cons (list entry (car binding) (car pattern) value) (- indices consumed)))
                     (offset
                      ;; A subscript may take the address of its receiver
                      ;; implicitly.  The actual operand is still a value.
                      (let ((implicit (and (eq (car binding) (car params))
                                           (= offset 1)
                                           (equal (treesit-node-type call) "index_expression"))))
                        (cons value (+ (- indices consumed) (if implicit 0 offset))))))))
            :unresolved)))))

(defun jai-ts-mode-call-receiver (entry call name)
  "Bind NAME in a dependent return such as table.Value_Type or T.Value.
Return a generic argument binding, :unresolved for missing arguments,
or nil for a qualifier unrelated to the procedure's parameters."
  (or (jai-ts-mode-call-generic entry call name 0)
      (when-let* ((params (jai-ts-mode-entry-parameters entry))
                  (param (assoc name params)))
        (if-let* ((arg (jai-ts-mode-call--argument params call param)))
            (cons arg 0)
          :unresolved))))

(provide 'jai-ts-mode-call)
;;; jai-ts-mode-call.el ends here
