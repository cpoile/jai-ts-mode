;;; jai-ts-mode-types.el --- Resolve concrete Jai members -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'jai-ts-mode-index)

(defun jai-ts-mode-types--read-members (entry)
  "Read direct fields only.  Keep parser nodes out of the shared index."
  (save-restriction
    (widen)
    (let* ((id (treesit-node-at (jai-ts-mode-index-position entry) 'jai))
           (decl (treesit-node-parent id))
           (block (jai-ts-mode-index-child decl "block"))
           fields)
      (when (and block (equal (treesit-node-text id t) (jai-ts-mode-entry-name entry))
                 (equal (treesit-node-type decl) (jai-ts-mode-entry-kind entry)))
        (dolist (field (treesit-node-children block t))
          (dolist (name (treesit-node-children field t))
            (when (jai-ts-mode-declaration-name-p name)
              (push (jai-ts-mode-index--entry field name (jai-ts-mode-entry-file entry) 'member)
                    fields)))))
      (nreverse fields))))

(defun jai-ts-mode-types--members (entry)
  "Lazily materialize fields only for the requested aggregate."
  (when (member (jai-ts-mode-entry-kind entry) '("struct_declaration" "enum_declaration"))
    (when (eq :unknown (jai-ts-mode-entry-members entry))
      (let* ((file (jai-ts-mode-entry-file entry))
             (buf (if file (get-file-buffer file) (current-buffer))))
        (setf (jai-ts-mode-entry-members entry)
              (cond (buf (with-current-buffer buf (jai-ts-mode-types--read-members entry)))
                    ((file-readable-p file)
                     (with-temp-buffer
                       (insert-file-contents file)
                       (treesit-parser-create 'jai)
                       (jai-ts-mode-types--read-members entry)))))))
    (jai-ts-mode-entry-members entry)))

(defun jai-ts-mode-types--lookup (name namespace locals)
  "Resolve NAME without falling through a shadowing lexical binding."
  (if-let* ((binding (and (not namespace) (assoc name locals))))
      (when-let* ((id (cdr binding)))
        (list (jai-ts-mode-index--entry (treesit-node-parent id) id buffer-file-name 'local)))
    (gethash name (jai-ts-mode-index-visible namespace))))

(defun jai-ts-mode-types--resolve (type namespace locals indices)
  "Resolve an explicit TYPE with INDICES subscripts, retaining module context."
  (when type
    (setq type (replace-regexp-in-string "[ \t\n]" "" type))
    (dotimes (_ indices)
      (setq type (if (string-match (rx bos (or (seq "[" (* (not (any "]"))) "]") "*")) type)
                     (substring type (match-end 0)) "")))
    (when (string-match (rx bos (* "*") (optional (group (+ (any alnum "_"))) ".")
                            (group (+ (any alnum "_"))) eos) type)
      (let* ((ns (or (match-string 1 type) namespace))
             (name (match-string 2 type))
             (entries (jai-ts-mode-types--lookup name ns locals)))
        (when (length= entries 1)
          (cons (jai-ts-mode-types--members (car entries)) ns))))))

(defun jai-ts-mode-types--expression (node locals indices depth)
  "Return (MEMBERS . NAMESPACE) for NODE, bounding initializer recursion."
  (when (and node (< depth 24))
    (cl-labels
        ((recur (expr &optional subscripts)
           (jai-ts-mode-types--expression expr locals (or subscripts indices) (1+ depth)))
         (field (expr key) (treesit-node-child-by-field-name expr key))
         (select (expr)
           (if (equal (treesit-node-type expr) "identifier")
               (cons (jai-ts-mode-types--lookup (treesit-node-text expr t) nil locals) nil)
             (when (equal (treesit-node-type expr) "member_expression")
               (let* ((obj (recur (field expr "object") 0))
                      (name (treesit-node-text (field expr "member") t)))
                 (cons (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e))) (car obj))
                       (cdr obj)))))))
      (pcase (treesit-node-type node)
        ("parenthesized_expression" (recur (treesit-node-child node 0 t)))
        ("index_expression" (recur (field node "object") (1+ indices)))
        ((or "cast_expression" "struct_literal")
         (jai-ts-mode-types--resolve (treesit-node-text (field node "type") t) nil locals indices))
        ("call_expression"
         (let* ((selected (select (field node "function")))
                (types (delete-dups (mapcar #'jai-ts-mode-entry-result (car selected)))))
           (when (length= types 1)
             (jai-ts-mode-types--resolve (car types) (cdr selected) locals indices))))
        ((or "identifier" "member_expression")
         (pcase-let* ((`(,entries . ,ns) (select node))
                      (entry (and (length= entries 1) (car entries))))
           (when entry
             (cond
              ((and (equal (jai-ts-mode-entry-kind entry) "import") (zerop indices))
               (let ((alias (jai-ts-mode-entry-name entry)))
                 (cons (apply #'append (hash-table-values (jai-ts-mode-index-visible alias))) alias)))
              ((jai-ts-mode-entry-type entry)
               (jai-ts-mode-types--resolve (jai-ts-mode-entry-type entry) ns locals indices))
              ((and (eq (jai-ts-mode-entry-scope entry) 'local)
                    (equal (jai-ts-mode-entry-kind entry) "variable_declaration"))
               (let ((value (field (treesit-node-parent (cdr (assoc (jai-ts-mode-entry-name entry) locals)))
                                   "value")))
                 (when (and value (< (treesit-node-start value) (treesit-node-start node)))
                   (recur value))))
              ((zerop indices) (cons (jai-ts-mode-types--members entry) ns))))))))))

(defun jai-ts-mode-types-at-dot (dot locals)
  "Find the complete receiver ending before DOT, even during error recovery."
  (let* ((end (save-excursion (goto-char dot) (skip-chars-backward " \t\n") (point)))
         (node (treesit-node-at (max (point-min) (1- end)) 'jai))
         receiver)
    (while (and node (= end (treesit-node-end node)))
      (when (member (treesit-node-type node)
                    '("identifier" "member_expression" "index_expression" "call_expression"
                      "parenthesized_expression" "cast_expression" "struct_literal"))
        (setq receiver node))
      (setq node (treesit-node-parent node)))
    (jai-ts-mode-index--table (car (jai-ts-mode-types--expression receiver locals 0 0)))))

(defun jai-ts-mode-types-lookup (name node)
  "Resolve NAME at NODE for both Eldoc and definition jumps."
  (if (and node (equal (treesit-node-field-name node) "member"))
      (let* ((obj (treesit-node-child (treesit-node-parent node) 0 t))
             (locals (jai-ts-mode-visible-locals node (treesit-node-start node)))
             (members (car (jai-ts-mode-types--expression obj locals 0 0))))
        (seq-filter (lambda (e) (equal name (jai-ts-mode-entry-name e))) members))
    (gethash name (jai-ts-mode-index-visible))))

(provide 'jai-ts-mode-types)
;;; jai-ts-mode-types.el ends here
