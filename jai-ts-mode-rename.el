;;; jai-ts-mode-rename.el --- Compiler-checked project rename -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: MIT
;;; Code:

(require 'project)
(require 'json)
(require 'diff-mode)
(require 'jai-ts-mode-scope)
(require 'jai-ts-mode-tools)
(require 'subr-x)

(require 'jai-ts-mode-index)

;; The token number is stable across the two parses. Character positions
;; are for Emacs edits. Only the compiler protocol uses UTF-8 byte columns.
(cl-defstruct (jai-ts-mode-rename--token (:conc-name jai-ts-mode-rt-))
  id file line pos name declaration targets)

(defun jai-ts-mode-rename--contents ()
  (save-restriction
    (widen)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun jai-ts-mode-rename--snapshot (root)
  "Collect source texts, including unsaved buffers, independently of Git."
  (let ((root (file-name-as-directory (file-truename root)))
        (case-fold-search t)
        (visiting (make-hash-table :test #'equal))
        files)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (and buffer-file-name (not (buffer-base-buffer))
                   (string-match-p "\\.jai\\'" buffer-file-name)
                   (equal (file-remote-p buffer-file-name) (file-remote-p root))
                   (file-in-directory-p buffer-file-name root))
          (let ((path (file-truename buffer-file-name)))
            (when (or (gethash path visiting) (not (verify-visited-file-modtime buf)))
              (user-error "Conflicting buffer or disk changes in %s" path))
            (puthash path buf visiting)
            (push path files)))))
    (dolist (path (directory-files-recursively
                   root "\\.jai\\'" nil
                   (lambda (dir)
                     (unless (equal ".git" (file-name-nondirectory dir))
                       (when (file-symlink-p dir)
                         (user-error "Cannot verify linked directory %s" dir))
                       t))
                   t)) ; Make the predicate see linked directories before descent.
      ;; Emacs creates .#name.jai lock files when editing a buffer.
      (unless (string-prefix-p ".#" (file-name-nondirectory path))
        (when (or (file-symlink-p path) (not (file-regular-p path)))
          (user-error "Cannot verify linked or special file %s" path))
        (push (file-truename path) files)))
    (cl-loop for path in (sort (delete-dups files) #'string<)
             for file = (file-relative-name path root)
             for buf = (gethash path visiting)
             do (when (or (string-match-p "[\t\n\r]" file)
                          (file-name-absolute-p file) (string-prefix-p "../" file))
                  (user-error "Unsupported source path %s" file))
             collect (cons file
                           (if buf (with-current-buffer buf (jai-ts-mode-rename--contents))
                             (with-temp-buffer
                               (let ((coding-system-for-read 'utf-8))
                                 (insert-file-contents path))
                               (buffer-string)))))))

(defun jai-ts-mode-rename--inventory (sources old new locations)
  "Index parser identifiers in SOURCES, independently of compiler coverage."
  (let ((index 0) tokens)
    (pcase-dolist (`(,file . ,source) sources)
      (with-temp-buffer
        (insert source)
        (treesit-parser-create 'jai)
        (let ((root (treesit-buffer-root-node 'jai)) (line 1))
          (when (and (treesit-node-check root 'has-error)
                     (or (string-search old source) (string-search new source)
                         (string-search "\\" source)))
            (user-error "Cannot verify %s due to a Jai parse error" file))
          (goto-char (point-min))
          (dolist (node (treesit-query-capture root '((identifier) @id) nil nil t))
            (let* ((pos (treesit-node-start node))
                   (name (jai-ts-mode--identifier node))
                   (relevant (or (equal name old) (equal name new))))
              (cl-incf line (how-many "\n" (point) pos))
              (goto-char pos)
              (when (and relevant (not (equal name (treesit-node-text node t))))
                (user-error "Continued identifier at %s:%d" file line))
              (let ((token (make-jai-ts-mode-rename--token
                            :file file :pos pos :line line :id index :name name
                            :declaration (and (jai-ts-mode-declaration-name-p node) t)))
                    (column (1+ (- (position-bytes pos)
                                   (position-bytes (line-beginning-position))))))
                (puthash (list file line column) token locations)
                (push token tokens)
                (cl-incf index)))))))
    (vconcat (nreverse tokens))))

(defun jai-ts-mode-rename--record (fields root locations old new)
  "Attach a single compiler binding to its source token."
  (pcase fields
    (`(,src ,line ,col ,name ,dst ,dl ,dc ,decl)
     (let* ((key (lambda (path l c)
                   (list (if (string-prefix-p root path) (substring path (length root)) path)
                         (string-to-number l) (string-to-number c))))
            (from (funcall key src line col))
            (to (funcall key dst dl dc))
            (token (gethash from locations))
            (target (gethash to locations)))
       (when (or (member name (list old new)) (member decl (list old new)))
         (unless (and token (equal name (jai-ts-mode-rt-name token))
                      (equal name decl)
                      (or (not (string-prefix-p root dst))
                          (and target (equal decl (jai-ts-mode-rt-name target)))))
           (user-error "Cannot map compiler reference %s at %s:%s:%s" name src line col)))
       (when (and token (equal name (jai-ts-mode-rt-name token)))
         (cl-pushnew (if target (jai-ts-mode-rt-id target) (cons decl to))
                     (jai-ts-mode-rt-targets token) :test #'equal))))
    (_ (user-error "Invalid Jai compiler reference record"))))

(defun jai-ts-mode-rename--compiler ()
  "Find Jai on the source host. Return the path as seen by that host."
  (or (if (not (file-remote-p default-directory))
          (executable-find "jai")
        (let* ((windows (executable-find "cygpath" t))
               (name (cond (windows "jai.exe")
                           ((with-temp-buffer
                              (and (eq 0 (process-file "uname" nil t nil "-s"))
                                   (equal (string-trim (buffer-string)) "Darwin")))
                            "jai-macos")
                           (t "jai-linux"))))
          (or (when-let* ((sdk (and jai-ts-mode-jai-directory (jai-ts-mode-index-sdk)))
                          (exe (expand-file-name (concat "bin/" name) sdk))
                          ((file-executable-p exe)))
                (file-local-name exe))
              (unless windows (executable-find "jai" t))
              (executable-find name t))))
      (user-error "Cannot find Jai on the source host")))

(defun jai-ts-mode-rename--temp-directory (windows)
  "Make a private working directory on the source host.
MSYS can create directories but rejects TRAMP's explicit chmod."
  (if (not windows) (make-nearby-temp-file "jai-rename-" t)
    (let ((default-directory (file-name-as-directory (temporary-file-directory))))
      (with-temp-buffer
        (unless (eq 0 (process-file "mktemp" nil t nil "-d" "jai-rename-XXXXXXXXXX"))
          (user-error "Cannot create temporary Jai directory"))
        (let ((name (string-trim (buffer-string))))
          (unless (string-match-p "\\`jai-rename-[a-zA-Z0-9]\\{10\\}\\'" name)
            (user-error "Invalid temporary directory name"))
          (expand-file-name name))))))

(defun jai-ts-mode-rename--mkdir (dir windows)
  (if windows
      (unless (eq 0 (process-file "mkdir" nil nil nil "-p" (file-local-name (expand-file-name dir))))
        (user-error "Cannot create Jai directory %s" dir))
    (make-directory dir t)))

(defun jai-ts-mode-rename--compiler-directory (windows)
  "Return the compiler working directory, translating MSYS paths on WINDOWS."
  (let ((dir (file-local-name default-directory)))
    (if windows
        ;; MSYS paths (especially /tmp) may be unrelated to drive paths.
        (with-temp-buffer
          (unless (eq 0 (process-file "cygpath" nil t nil "-am" dir))
            (user-error "Cannot translate the remote Jai build directory"))
          (file-name-as-directory (string-trim (buffer-string))))
      dir)))

(defun jai-ts-mode-rename--analyze (sources entry old new compiler)
  "Run COMPILER in a fresh mirror and return the bound token vector."
  (let* ((locations (make-hash-table :test #'equal))
         (tokens (jai-ts-mode-rename--inventory sources old new locations))
         (helper (expand-file-name "jai-ts-mode-rename.jai" jai-ts-mode-tools--directory))
         (remote (file-remote-p default-directory))
         (windows (and remote (string-suffix-p ".exe" compiler t)))
         (temp (jai-ts-mode-rename--temp-directory windows))
         (root (file-name-as-directory (expand-file-name "project" temp)))
         (coding-system-for-write 'utf-8-unix)
         (coding-system-for-read 'utf-8))
    (unwind-protect
        (let ((default-directory (file-name-as-directory (file-truename temp))))
          (unless (equal remote (file-remote-p default-directory))
            (user-error "Cannot create a temporary directory on the source host"))
          (when remote
            (let ((copy (expand-file-name "jai-ts-mode-rename.jai")))
              ;; Straight can install the helper as a symlink to a local checkout.
              (copy-file (file-truename helper) copy)
              (setq helper copy)))
          (jai-ts-mode-rename--mkdir root windows)
          (with-temp-buffer
            (let ((default-directory root) dirs)
              (pcase-dolist (`(,file . ,text) sources)
                (when-let* ((dir (file-name-directory file)) ((not (member dir dirs))))
                  (jai-ts-mode-rename--mkdir dir windows)
                  (push dir dirs))
                (write-region text nil file nil 'silent))))
          (with-temp-buffer
            (let* ((native-root (concat (jai-ts-mode-rename--compiler-directory windows) "project/"))
                   (main (concat native-root entry))
                   (modules (concat (file-name-directory main) "modules"))
                   (default-directory root)
                   (status (process-file compiler nil '(t t) nil (file-local-name helper)
                                         "-quiet" "-no_color" "-" main native-root modules))
                   (case-fold-search nil))
              (goto-char (point-min))
              (unless (and (equal status 0) (re-search-forward "^JAI-REF-DONE\r?$" nil t))
                (goto-char (point-min))
                (flush-lines "^JAI-REF\t")
                (let ((log (get-buffer-create "*Jai Rename Diagnostics*"))
                      (text (buffer-string)))
                  (with-current-buffer log
                    (let ((inhibit-read-only t))
                      (erase-buffer) (insert text) (goto-char (point-min)) (special-mode)))
                  (display-buffer log))
                (user-error "Jai typecheck failed for %s (see *Jai Rename Diagnostics*)" entry))
              (goto-char (point-min))
              (while (re-search-forward "^JAI-REF\t\\(.*\\)$" nil t)
                (jai-ts-mode-rename--record
                 (split-string (string-trim-right (match-string 1) "\r") "\t" nil)
                 native-root locations old new))))
          ;; A metaprogram can rewrite its own inputs during typechecking.
          (unless (equal (sort (copy-sequence sources)
                               (lambda (a b) (string< (car a) (car b))))
                         (jai-ts-mode-rename--snapshot root))
            (user-error "Jai sources changed in the temporary build"))
          (cl-loop for token across tokens
                   when (member (jai-ts-mode-rt-name token) (list old new))
                   do (unless (length= (jai-ts-mode-rt-targets token) 1)
                        (user-error "%s binding for %s at %s:%d"
                                    (if (jai-ts-mode-rt-targets token) "Ambiguous" "Missing")
                                    (jai-ts-mode-rt-name token)
                                    (jai-ts-mode-rt-file token) (jai-ts-mode-rt-line token))))
          tokens)
      (delete-directory temp t))))

(defun jai-ts-mode-rename--replace (edits new &optional offset)
  "Apply EDITS in reverse source order to the current, widened buffer."
  (dolist (token edits)
    (let* ((beg (+ (or offset 0) (jai-ts-mode-rt-pos token)))
           (end (+ beg (length (jai-ts-mode-rt-name token)))))
      (unless (equal (buffer-substring-no-properties beg end) (jai-ts-mode-rt-name token))
        (user-error "Stale Jai rename location in %s" (buffer-name)))
      (goto-char beg)
      (delete-region beg end)
      (insert new))))

(defun jai-ts-mode-rename--verify (before after target new)
  "Compare declaration identities, including unedited uses of NEW."
  (unless (= (length before) (length after))
    (user-error "Rename changed the identifier count"))
  (cl-loop for a across before for b across after
           for prior = (jai-ts-mode-rt-targets a)
           for current = (jai-ts-mode-rt-targets b)
           unless (and (equal (jai-ts-mode-rt-file a) (jai-ts-mode-rt-file b))
                       (equal (jai-ts-mode-rt-declaration a) (jai-ts-mode-rt-declaration b))
                       (equal (if (member target prior) new (jai-ts-mode-rt-name a))
                              (jai-ts-mode-rt-name b))
                       (= (length prior) (length current))
                       (seq-every-p (lambda (id) (member id current)) prior))
           do (user-error "Rename changes the binding of %s at %s:%d"
                          (jai-ts-mode-rt-name a) (jai-ts-mode-rt-file a) (jai-ts-mode-rt-line a))))

(defun jai-ts-mode-rename--plan (sources entry file pos old new)
  "Return (EDITS PROPOSED) only after verifying both compilations."
  (let* ((compiler (jai-ts-mode-rename--compiler))
         (before (jai-ts-mode-rename--analyze sources entry old new compiler))
         (origin (seq-find (lambda (tok)
                             (and (equal file (jai-ts-mode-rt-file tok))
                                  (= pos (jai-ts-mode-rt-pos tok))
                                  (equal old (jai-ts-mode-rt-name tok))))
                           before))
         (target (and origin (car (jai-ts-mode-rt-targets origin))))
         (edits (make-hash-table :test #'equal))
         (proposed (copy-alist sources)))
    (unless (and (integerp target) (jai-ts-mode-rt-declaration (aref before target))
                 (equal (jai-ts-mode-rt-targets (aref before target)) (list target)))
      (user-error "No unique project declaration for %s" old))
    (cl-loop for tok across before
             when (member target (jai-ts-mode-rt-targets tok))
             do (unless (and (equal old (jai-ts-mode-rt-name tok))
                             (length= (jai-ts-mode-rt-targets tok) 1))
                  (user-error "Shared source token at %s:%d"
                              (jai-ts-mode-rt-file tok) (jai-ts-mode-rt-line tok)))
             (push tok (gethash (jai-ts-mode-rt-file tok) edits)))
    (dolist (source proposed)
      (when-let* ((changes (gethash (car source) edits)))
        (with-temp-buffer
          (insert (cdr source))
          (jai-ts-mode-rename--replace changes new)
          (setcdr source (buffer-string)))))
    (jai-ts-mode-rename--verify before (jai-ts-mode-rename--analyze proposed entry old new compiler)
                                target new)
    (list edits proposed)))

(defun jai-ts-mode-rename--preview (sources edits proposed old new &optional line-offset)
  "Display just the changed lines, grouped by source file."
  (let ((buffer (get-buffer-create "*Jai Rename*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (if line-offset (format "Rename local variable %s to %s\n" old new)
                  (format "Rename %s to %s in %d file(s)\n" old new (hash-table-count edits))))
        (pcase-dolist (`(,file . ,text) sources)
          (when-let* ((changes (gethash file edits)))
            (insert (propertize (format "\n%s  (%d)\n" file (length changes)) 'face 'bold))
            (let ((before (vconcat (split-string text "\n")))
                  (after (vconcat (split-string (cdr (assoc file proposed)) "\n"))))
              (dolist (line (delete-dups (mapcar #'jai-ts-mode-rt-line (reverse changes))))
                (insert (propertize (format "%5d - %s\n" (+ line (or line-offset 0))
                                            (aref before (1- line)))
                                    'face 'diff-removed)
                        (propertize (format "      + %s\n" (aref after (1- line)))
                                    'face 'diff-added))))))
        (goto-char (point-min))
        (special-mode)))
    (save-window-excursion
      (pop-to-buffer buffer)
      (yes-or-no-p "Apply these changes to buffers without saving? "))))

(defvar jai-ts-mode-rename--last nil
  "The most recent successful rename in this Emacs, as (OLD NEW . FILES).")

(cl-defstruct (jai-ts-mode-rename--undo-file (:conc-name jai-ts-mode-ru-))
  buffer file truename modtime tick modified original-hash renamed-hash inverse)

(defun jai-ts-mode-rename--atomic (buffers fn)
  "Run FN as one cancellable change group across BUFFERS."
  (let ((undo-outer-limit nil) (undo-limit most-positive-fixnum)
        (undo-strong-limit most-positive-fixnum)
        group done)
    (dolist (buf buffers)
      (with-current-buffer buf
        (barf-if-buffer-read-only)
        (when (eq buffer-undo-list t)
          (user-error "Undo disabled in %s" (buffer-name)))
        (setq group (nconc (prepare-change-group buf) group))))
    (unwind-protect
        (progn
          (activate-change-group group)
          (funcall fn)
          (setq done t))
      (if done (accept-change-group group)
        ;; A change hook may itself have caused the failure.
        (let ((inhibit-modification-hooks t))
          (cancel-change-group group))))))

(defun jai-ts-mode-rename--commit (buffers edits new verify &optional offset)
  "Apply EDITS in BUFFERS and remember their inverse only if VERIFY succeeds."
  (let* ((old (jai-ts-mode-rt-name (car (gethash (caar buffers) edits))))
         (delta (- (length new) (length old)))
         (files
          (cl-loop for (file . buf) in buffers
                   for changes = (gethash file edits)
                   collect
                   (with-current-buffer buf
                     (make-jai-ts-mode-rename--undo-file
                      :buffer buf :file buffer-file-name :truename buffer-file-truename
                      :modtime (visited-file-modtime) :modified (buffer-modified-p)
                      :original-hash (buffer-hash)
                      ;; Changes are right-to-left. Each earlier occurrence
                      ;; shifts this position by DELTA characters.
                      :inverse
                      (cl-loop for token in changes
                               for earlier downfrom (1- (length changes))
                               collect (make-jai-ts-mode-rename--token
                                        :name new :pos (+ (or offset 0) (jai-ts-mode-rt-pos token)
                                                          (* earlier delta)))))))))
    (jai-ts-mode-rename--atomic
     (mapcar #'cdr buffers)
     (lambda ()
       (pcase-dolist (`(,file . ,buf) buffers)
         (with-current-buffer buf
           (save-excursion
             (save-restriction
               (widen)
               (jai-ts-mode-rename--replace (gethash file edits) new offset)))))
       (funcall verify)
       (dolist (item files)
         (with-current-buffer (jai-ts-mode-ru-buffer item)
           (setf (jai-ts-mode-ru-tick item) (buffer-chars-modified-tick)
                 (jai-ts-mode-ru-renamed-hash item) (buffer-hash))))))
    (setq jai-ts-mode-rename--last (cons old (cons new files)))))

(defun jai-ts-mode-rename--reverse (files old)
  "Restore OLD in FILES, retaining a valid undo record on rollback."
  (let (done)
    (unwind-protect
        (progn
          (jai-ts-mode-rename--atomic
           (mapcar #'jai-ts-mode-ru-buffer files)
           (lambda ()
             (dolist (item files)
               (with-current-buffer (jai-ts-mode-ru-buffer item)
                 (save-excursion
                   (save-restriction
                     (widen)
                     (jai-ts-mode-rename--replace (jai-ts-mode-ru-inverse item) old)))))
             ;; Check every buffer after all hooks have run, before marking
             ;; a previously clean buffer unmodified.
             (dolist (item files)
               (unless (equal (buffer-hash (jai-ts-mode-ru-buffer item))
                              (jai-ts-mode-ru-original-hash item))
                 (user-error "Jai undo did not restore %s" (jai-ts-mode-ru-file item))))))
          (setq done t))
      ;; Rolling back edits advances character ticks even when all text
      ;; is restored. Permit a retry only for unchanged contents.
      (unless done
        (dolist (item files)
          (let ((buf (jai-ts-mode-ru-buffer item)))
            (when (and (buffer-live-p buf)
                       (equal (buffer-hash buf) (jai-ts-mode-ru-renamed-hash item)))
              (setf (jai-ts-mode-ru-tick item) (buffer-chars-modified-tick buf)))))))))

(defun jai-ts-mode-rename--undo ()
  "Reverse exactly one rename, without invoking Jai or consuming ordinary undo."
  (unless jai-ts-mode-rename--last (user-error "No Jai rename to undo"))
  (pcase-let ((`(,old ,new . ,files) jai-ts-mode-rename--last))
    (dolist (item files)
      (let ((buf (jai-ts-mode-ru-buffer item)))
        (unless (and (buffer-live-p buf)
                     (with-current-buffer buf
                       (and (equal buffer-file-name (jai-ts-mode-ru-file item))
                            (equal (abbreviate-file-name (file-truename buffer-file-name))
                                   (jai-ts-mode-ru-truename item))
                            (= (buffer-chars-modified-tick) (jai-ts-mode-ru-tick item))
                            (buffer-modified-p)
                            (equal (visited-file-modtime) (jai-ts-mode-ru-modtime item))
                            (verify-visited-file-modtime buf))))
          (user-error "Cannot undo Jai rename: %s changed or closed" (jai-ts-mode-ru-file item)))))
    (jai-ts-mode-rename--reverse files old)
    (setq jai-ts-mode-rename--last nil)
    (dolist (item files)
      (with-current-buffer (jai-ts-mode-ru-buffer item)
        (set-buffer-modified-p (jai-ts-mode-ru-modified item))))
    (message "Undid Jai rename from %s to %s in %d buffer(s)" old new (length files))))

(defun jai-ts-mode-rename--apply (root sources edits proposed new)
  "Apply as one change group, cancelling all buffers on any failure."
  (let (buffers)
    (dolist (source sources)
      (let ((file (car source)))
        (when (gethash file edits)
          (push (cons file (find-file-noselect (expand-file-name file root))) buffers))))
    (unless (equal sources (jai-ts-mode-rename--snapshot root))
      (user-error "Jai sources changed during rename, please retry"))
    (jai-ts-mode-rename--commit
     buffers edits new
     (lambda ()
       (unless (equal proposed (jai-ts-mode-rename--snapshot root))
         (user-error "Buffer edits differ from the verified rename"))))))

(defun jai-ts-mode-rename--root (manual)
  "Resolve the project from the visited source, even when invoked elsewhere."
  (let* ((dir (file-name-directory buffer-file-name))
         (project (project-current nil dir))
         (detected (if project (project-root project)
                     (locate-dominating-file
                      dir (lambda (parent)
                            (or (file-regular-p (expand-file-name ".projectile" parent))
                                (file-regular-p (expand-file-name "jails.json" parent)))))))
         (root (if (and detected (not manual)) detected
                 (read-directory-name "Jai project root: " (or detected dir) nil t))))
    (unless (and (equal (file-remote-p root) (file-remote-p buffer-file-name))
                 (file-in-directory-p buffer-file-name root))
      (user-error "Choose a project containing this file on the same host"))
    (file-name-as-directory (file-truename (expand-file-name root)))))

(defun jai-ts-mode-rename--jails-entry (root sources)
  "Use a single project-relative source from jails.json when available."
  (when-let* ((config (expand-file-name "jails.json" root))
              ((file-readable-p config))
              (roots (ignore-errors
                       (with-temp-buffer
                         (insert-file-contents config)
                         ;; Emacs 29 can be built without native JSON.
                         (let ((json-object-type 'hash-table)
                               (json-array-type 'vector)
                               (json-key-type 'string))
                           (gethash "roots" (json-read))))))
              ((vectorp roots)) ((length= roots 1))
              (entry (aref roots 0)) ((stringp entry)))
    (car (assoc (string-remove-prefix "./" (subst-char-in-string ?\\ ?/ entry)) sources))))

(defun jai-ts-mode-rename--entry (root sources file manual)
  "Choose an entry for FILE without narrowing the project scan."
  (let* ((configured (when-let* ((entry (jai-ts-mode-index-entry)))
                       (file-relative-name (file-truename entry) (file-truename root))))
         (mains (seq-filter (lambda (file) (equal (file-name-nondirectory file) "main.jai"))
                            (mapcar #'car sources)))
         (nearby (cl-loop for main in mains
                          for dir = (or (file-name-directory main) "")
                          when (string-prefix-p dir file) collect main))
         (entry (or (and (not manual)
                         (or configured
                             (car (sort nearby (lambda (a b) (> (length a) (length b)))))
                             (jai-ts-mode-rename--jails-entry root sources)
                             (and (length= mains 1) (car mains))
                             (and (length= sources 1) (caar sources))))
                    (completing-read "Jai application entry: " sources nil t))))
    (unless (assoc entry sources)
      (user-error "Jai entry is outside this project or missing"))
    entry))

(defconst jai-ts-mode-rename--special-names
  '("it" "it_index" "_" "xx" "int" "float" "float32" "float64" "bool"
    "s8" "s16" "s32" "s64" "u8" "u16" "u32" "u64" "string" "void" "Type" "Any"
    "for" "if" "ifx" "then" "else" "case" "return" "struct" "while" "break"
    "continue" "remove" "using" "defer" "size_of" "type_of" "code_of"
    "initializer_of" "type_info" "null" "enum" "true" "false" "inline"
    "no_inline" "cast" "auto_cast" "context" "push_context" "operator"
    "is_constant" "enum_flags" "union" "interface")
  "Let Jai check implicit names, primitives and contextual keywords.")

(defun jai-ts-mode-rename--simple-procedure-p (proc)
  "Exclude constructs that can introduce names outside lexical lookup."
  (and (equal (treesit-node-type proc) "procedure_declaration")
       (equal (treesit-node-type (treesit-node-parent proc)) "source_file")
       (not (treesit-node-check proc 'has-error))
       (not (treesit-search-subtree
             proc
             (lambda (n)
               (let ((kind (treesit-node-type n)))
                 (or (member kind '("compiler_directive" "string_directive" "tagged_union_binding"
                                    "using_prefix" "procedure_literal"
                                    "quick_lambda" "struct_type" "enum_type" "struct_declaration"
                                    "enum_declaration" "asm_statement" "push_context_statement"
                                    "scope_modifier" "polymorphic_type" "mixed_assignment"
                                    "$" "$$" "`"))
                     (and (equal kind "procedure_declaration") (not (treesit-node-eq n proc)))
                     (and (equal kind "field_initializer")
                          (not (equal (treesit-node-type (treesit-node-child-by-field-name n "name"))
                                      "identifier"))))))
             nil t))))

(defun jai-ts-mode-rename--local-sites (node proc old new)
  "Require a single block variable and account for every spelling in PROC."
  (when-let* ((sites (jai-ts-mode-local-occurrences node))
              (decl (treesit-node-parent (car sites)))
              ((equal (treesit-node-type decl) "variable_declaration"))
              ((equal (treesit-node-type (treesit-node-parent decl)) "block"))
              ((not (jai-ts-mode--identifiers-named proc new))))
    (let (positions)
      (catch 'uncertain
        (dolist (id (jai-ts-mode--identifiers-named proc old))
          (let ((field (treesit-node-field-name id))
                (parent (treesit-node-type (treesit-node-parent id))))
            (unless (or (equal field "member")
                        (and (equal parent "field_initializer") (equal field "name")))
              ;; A label or modifier can look like a bare variable to xref.
              (when (or (not (equal old (treesit-node-text id t)))
                        (member field '("label" "expansion" "operator"))
                        (member parent '("break_statement" "continue_statement" "remove_statement"))
                        (and (equal parent "cast_expression") (not (equal field "value")))
                        (and (equal parent "return_statement")
                             (let ((prev (treesit-node-prev-sibling id)))
                               (while (and prev (treesit-node-check prev 'extra))
                                 (setq prev (treesit-node-prev-sibling prev)))
                               (equal (treesit-node-type prev) ","))))
                (throw 'uncertain nil))
              (push (treesit-node-start id) positions))))
        (when (equal (nreverse positions) (mapcar #'treesit-node-start sites))
          sites)))))

(defun jai-ts-mode-rename--local (node old new)
  "Handle a simple variable entirely in memory, returning nil for fallback.
A declined preview counts as handled.  Never start a build on cancellation."
  (when-let* (((not (or (member old jai-ts-mode-rename--special-names)
                        (member new jai-ts-mode-rename--special-names))))
              (proc (jai-ts-mode--procedure node))
              ((jai-ts-mode-rename--simple-procedure-p proc))
              (sites (jai-ts-mode-rename--local-sites node proc old new)))
    (let* ((file buffer-file-name)
           (tick (buffer-chars-modified-tick))
           (offset (1- (treesit-node-start proc)))
           (line-offset (1- (line-number-at-pos (1+ offset))))
           (original (treesit-node-text proc t))
           (shape (treesit-node-string proc))
           (delta (- (length new) (length old)))
           (edits (make-hash-table :test #'equal))
           changes expected proposed)
      (with-temp-buffer
        (insert original)
        (cl-loop for id in sites for i from 0
                 for pos = (- (treesit-node-start id) offset)
                 do (push (make-jai-ts-mode-rename--token :pos pos :line (line-number-at-pos pos)
                                                         :name old) changes)
                 (push (+ pos (* i delta)) expected))
        (jai-ts-mode-rename--replace changes new)
        (treesit-parser-create 'jai)
        (let* ((root (treesit-buffer-root-node 'jai))
               (first (treesit-node-child root 0 t))
               (positions (nreverse expected)))
          (when (and (not (treesit-node-check root 'has-error))
                     (equal shape (treesit-node-string first))
                     (equal positions
                            (mapcar #'treesit-node-start
                                    (jai-ts-mode-local-occurrences
                                     (treesit-node-at (car positions) 'jai)))))
            (setq proposed (buffer-string)))))
      (when proposed
        (puthash file changes edits)
        (when (or (not jai-ts-mode-rename-preview)
                  (jai-ts-mode-rename--preview (list (cons file original)) edits
                                              (list (cons file proposed)) old new line-offset))
          (unless (and (equal file buffer-file-name) (= tick (buffer-chars-modified-tick))
                       (verify-visited-file-modtime (current-buffer)))
            (user-error "Jai source changed during rename, please retry"))
          (jai-ts-mode-rename--commit
           (list (cons file (current-buffer))) edits new
           (lambda ()
             (unless (equal proposed (buffer-substring-no-properties
                                      (1+ offset) (+ 1 offset (length proposed))))
               (user-error "Local edits differ from the checked rename")))
           offset)
          (message "Renamed local %s to %s (%d occurrences)" old new (length changes)))
        t))))

(defun jai-ts-mode-rename--trust (root)
  "Ask before executing Jai code unless this exact project ROOT is trusted.
ROOT is a canonical absolute directory name with a trailing slash."
  (when (string-match-p "[\r\n]" root)
    (user-error "Cannot record trust for a multiline project path"))
  (let ((file (locate-user-emacs-file "jai-rename-trusted-projects"))
        ;; Older TRAMP entries authorized local execution only.
        (grant (if (file-remote-p root) (concat "remote " root) root))
        (coding-system-for-read 'utf-8)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-buffer
      (when (file-exists-p file) (insert-file-contents file))
      (or (member grant (split-string (buffer-string) "\n" t))
          (pcase (car (read-multiple-choice
                       (format (if (file-remote-p root)
                                   "Trust %s? (can execute #run code on the remote host)"
                                 "Trust %s? (can execute #run code)")
                               root)
                       '((?y "yes" "Run the compiler for this rename only.")
                         (?n "no" "Cancel the rename.")
                         (?A "Always" "Remember this project across Emacs sessions."))))
            (?y t)
            (?A
             (goto-char (point-max))
             (write-region (concat (unless (bolp) "\n") grant "\n") nil file t 'silent)
             t))))))

(defun jai-ts-mode-rename--project (manual pos old new)
  (unless (file-readable-p (expand-file-name "jai-ts-mode-rename.jai" jai-ts-mode-tools--directory))
    (user-error "Install jai-ts-mode-rename.jai alongside jai-ts-mode-tools.el"))
  (let* ((root (jai-ts-mode-rename--root manual))
         (default-directory root)
         (file (file-relative-name (file-truename buffer-file-name) root))
         (sources (jai-ts-mode-rename--snapshot root))
         (entry (jai-ts-mode-rename--entry root sources file manual)))
    (unless (assoc file sources) (user-error "Source outside rename scope"))
    (when (jai-ts-mode-rename--trust root)
      (pcase-let ((`(,edits ,proposed)
                   (jai-ts-mode-rename--plan sources entry file pos old new)))
        (when (or (not jai-ts-mode-rename-preview)
                  (jai-ts-mode-rename--preview sources edits proposed old new))
          (jai-ts-mode-rename--apply root sources edits proposed new)
          (message "Renamed %s to %s in %d unsaved buffer(s)"
                   old new (hash-table-count edits)))))))

(defun jai-ts-mode-rename--run (prefix)
  (unless (and buffer-file-name (jai-ts-mode--parser))
    (user-error "Rename needs a Jai source buffer"))
  (save-restriction
    (widen)
    (let* ((node (jai-ts-mode--node-at-point))
           (old (and (equal (treesit-node-type node) "identifier")
                     (jai-ts-mode--identifier node))))
      (unless old (user-error "Place point on a Jai identifier"))
      (when (equal old "main") (user-error "Renaming the Jai entry point is unsupported"))
      (let* ((pos (treesit-node-start node))
             (tick (buffer-chars-modified-tick))
             (new (read-string (format "Rename %s to: " old) old))
             (case-fold-search nil))
        (when (equal new "main") (user-error "The Jai entry name main is reserved"))
        (unless (and (not (equal new old))
                     (string-match-p (rx bos (any "a-zA-Z_") (* (any "a-zA-Z_0-9")) eos) new))
          (user-error "Choose a different ASCII identifier"))
        (unless (= tick (buffer-chars-modified-tick))
          (user-error "Jai source changed while reading the name"))
        (unless (and (not prefix) (jai-ts-mode-rename--local node old new))
          (jai-ts-mode-rename--project (equal prefix '(16)) pos old new))))))

(provide 'jai-ts-mode-rename)
;;; jai-ts-mode-rename.el ends here
