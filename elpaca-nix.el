;;; elpaca-nix.el --- Nix package detection and lockfile tools for Elpaca  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Rami Chowdhury

;; Author: Rami Chowdhury <rami.chowdhury@gmail.com>
;; Maintainer: Rami Chowdhury <rami.chowdhury@gmail.com>
;; URL: https://github.com/necaris/elpaca-nix
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (elpaca "0.0.0"))
;; Keywords: convenience, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Helpers for Emacs configurations that combine Elpaca with Nix's
;; `emacsWithPackages' across heterogeneous hosts:
;;
;; - Auto-detect ELPA/MELPA packages installed by the Nix Emacs wrapper
;;   in `site-lisp/elpa', register them in `elpaca-ignored-dependencies',
;;   and load their autoload files.
;; - Register a `:skip-if-nix' `use-package' keyword (on by default) so
;;   packages already provided by Nix drop `:ensure' without changing
;;   their configuration or wrapping declarations in conditionals.
;; - Advise `elpaca-write-lock-file' to merge instead of overwrite so
;;   entries unqueued on the current host (for example, Nix-provided or
;;   platform-specific packages) stay in the lockfile.
;; - Verify that `elpaca.lock' matches the `use-package' and `elpaca'
;;   declarations across an init file and its required local modules.
;;
;; Usage:
;;
;; Call `elpaca-nix-setup' after `elpaca-wait' in your init file, before
;; queueing `use-package' declarations:
;;
;;   (require 'elpaca-nix)
;;   (elpaca-nix-setup)
;;
;; Run lockfile verification interactively with `M-x elpaca-nix-check-lock'
;; or in batch mode from CI / a Makefile:
;;
;;   `emacs --batch -L /path/to/elpaca-nix -L /path/to/elpaca -l elpaca-nix \
;;     -f elpaca-nix-check-lock-batch'

;;; Code:

(require 'cl-lib)
(require 'elpaca)
(require 'package)
(require 'seq)
(require 'subr-x)
(require 'use-package-core)

(declare-function elpaca--normalize-order "elpaca")
(declare-function elpaca-use-package--vc-to-order "elpaca-use-package")

;;;; Customization

(defgroup elpaca-nix nil
  "Nix package detection and lockfile tools for Elpaca."
  :group 'tools
  :prefix "elpaca-nix-"
  :link '(url-link :tag "GitHub" "https://github.com/necaris/elpaca-nix"))

(defcustom elpaca-nix-ignored-packages '(compat)
  "Package symbols ignored when scanning Nix `site-lisp/elpa' directories.
Useful for transitional or compatibility shims bundled by Nix that
should not suppress Elpaca dependency resolution."
  :type '(repeat symbol))

(defcustom elpaca-nix-skip-by-default t
  "When non-nil, `:skip-if-nix' defaults to t on `use-package' forms.
Changes take effect on the next call to `elpaca-nix-setup'."
  :type 'boolean)

(defcustom elpaca-nix-module-directories '("lisp")
  "Subdirectories relative to the init file searched for local modules.
`elpaca-nix-check-lock' follows `(require \\='MOD)' forms whose `MOD.el'
file exists in one of these directories."
  :type '(repeat string))

(defcustom elpaca-nix-emacs-mirror-repo "https://github.com/emacs-mirror/emacs"
  "Upstream mirror URL used for GNU ELPA `:core' packages.
When non-nil, `elpaca-nix-check-lock' verifies that every lockfile entry
referencing this repository shares a single `:ref'."
  :type '(choice (const :tag "Disable check" nil) string))

(defvar elpaca-nix-packages nil
  "List of package symbols detected from the Nix Emacs wrapper.")

;;;; Nix package detection

(defun elpaca-nix--site-lisp-elpa-dir (dir)
  "Return the `site-lisp/elpa' directory for `load-path' entry DIR, or nil."
  (when (stringp dir)
    (let ((clean (directory-file-name (expand-file-name dir))))
      (cond
       ((equal (file-name-nondirectory clean) "site-lisp")
        (expand-file-name "elpa" clean))
       ((and (equal (file-name-nondirectory clean) "elpa")
             (equal (file-name-nondirectory
                     (directory-file-name (file-name-directory clean)))
                    "site-lisp"))
        clean)))))

(defun elpaca-nix--dir-package-name (pkg)
  "Determine the package symbol for Nix ELPA directory PKG, or nil."
  (let ((pkg-file (car (directory-files pkg t "-pkg\\.el\\'")))
        (base (file-name-nondirectory pkg)))
    (or (when-let* ((desc (and pkg-file (ignore-errors (package-load-descriptor pkg)))))
          (package-desc-name desc))
        (when (and pkg-file (file-readable-p pkg-file))
          (let ((form (ignore-errors (car (elpaca-nix--read-forms pkg-file)))))
            (and (eq (car-safe form) 'define-package)
                 (stringp (cadr form))
                 (intern (cadr form)))))
        (when (string-match
               "\\`\\(.+?\\)-[0-9]+\\(?:\\.[0-9]+\\)*\\(?:[-._+]?\\(?:pre\\|alpha\\|beta\\|rc\\|git\\|snapshot\\)[0-9]*\\)?\\'"
               base)
          (intern (match-string 1 base))))))

;;;###autoload
(defun elpaca-nix-package-dirs ()
  "Return an alist (NAME . DIR) of packages the Nix Emacs wrapper provides.
Nix `emacsWithPackages' installs ELPA/MELPA packages (and their
transitive dependencies) under a `site-lisp/elpa/' tree on `load-path'.
Packages listed in `elpaca-nix-ignored-packages' are omitted."
  (let (pkgs seen-dirs)
    (dolist (dir load-path (nreverse pkgs))
      (let ((elpa (elpaca-nix--site-lisp-elpa-dir dir)))
        (when (and elpa
                   (not (member elpa seen-dirs))
                   (file-directory-p elpa))
          (push elpa seen-dirs)
          (dolist (pkg (directory-files elpa t "\\`[^.]"))
            (when (file-directory-p pkg)
              (when-let* ((name (elpaca-nix--dir-package-name pkg))
                          ((not (memq name elpaca-nix-ignored-packages)))
                          ((not (assq name pkgs))))
                (push (cons name pkg) pkgs)))))))))

;;;; `use-package' `:skip-if-nix' integration

(defun elpaca-nix--eval-quoted (form)
  "Unwrap and evaluate quoted or backquoted FORM, or return FORM as-is."
  (if (memq (car-safe form) '(quote \`))
      (ignore-errors (eval form t))
    form))

(defun elpaca-nix--target-package (name rest)
  "Return the package symbol ensured by `use-package' NAME and REST.
REST is the normalized keyword plist for the declaration."
  (let* ((spec (cl-some (lambda (kw)
                          (let ((val (plist-get rest kw)))
                            (and val (not (equal val '(nil))) val)))
                        '(:elpaca :straight :ensure)))
         (head (elpaca-nix--eval-quoted spec)))
    (while (consp head)
      (setq head (elpaca--first head)))
    (if (and (symbolp head)
             (not (keywordp head))
             (not (memq head '(t nil))))
        head
      (use-package-as-symbol name))))

(defun elpaca-nix--use-package-normalize (_name keyword args)
  "Normalize `:skip-if-nix' KEYWORD ARGS for `use-package'.
With no argument, default to t.  With one argument, evaluate it as a
macroexpansion-time boolean."
  (if (null args)
      t
    (use-package-only-one (symbol-name keyword) args
      (lambda (label arg)
        (ignore label)
        (and (eval arg t) t)))))

(defun elpaca-nix--use-package-handler (name _keyword skip rest state)
  "Handle `:skip-if-nix' for `use-package' declaration NAME.
When SKIP is non-nil and NAME (or its install target in REST) is in
`elpaca-nix-packages', disable package installation in REST before
continuing keyword processing with STATE."
  (let* ((name-sym (use-package-as-symbol name))
         (target (elpaca-nix--target-package name-sym rest))
         (rest (if (and skip (or (memq target elpaca-nix-packages)
                                 (memq name-sym elpaca-nix-packages)))
                   (let ((updated (plist-put (copy-sequence rest) :ensure nil)))
                     (dolist (kw '(:elpaca :straight))
                       (when (plist-member updated kw)
                         (setq updated (plist-put updated kw nil))))
                     updated)
                 rest)))
    (use-package-process-keywords name rest state)))

;;;; Multi-host lockfile merging

(defun elpaca-nix--read-lock-file (path)
  "Read the Elpaca lockfile alist from PATH, or nil if absent or empty.
Signals an error if PATH cannot be read as a valid Lisp alist."
  (when-let* (((file-exists-p path))
              (forms (elpaca-nix--read-forms path)))
    (let ((data (car forms)))
      (unless (and (null (cdr forms))
                   (listp data)
                   (cl-every (lambda (entry)
                               (and (consp entry)
                                    (symbolp (car entry))
                                    (plistp (cdr entry))))
                             data))
        (error "Invalid lockfile structure in %s" path))
      data)))

(defun elpaca-nix--merge-lock-file (fn path &optional elpacas)
  "Advise `elpaca-write-lock-file' (FN) to preserve unqueued entries.
Entries present in PATH before FN runs that are not in the freshly
written lockfile (for example, Nix-provided or platform-specific
packages) are carried over and sorted alongside ELPACAS."
  (let ((prev (ignore-errors (elpaca-nix--read-lock-file path))))
    (funcall fn path elpacas)
    (when prev
      (let* ((next (elpaca-nix--read-lock-file path))
             (carried (cl-remove-if (lambda (e) (assq (car e) next)) prev)))
        (when carried
          (elpaca--write-file path
            (pp (cl-sort (append next (copy-sequence carried))
                         #'string< :key #'car)))
          (message "Kept %d lock entries not queued here: %s"
                   (length carried)
                   (mapconcat (lambda (e) (symbol-name (car e)))
                              carried ", ")))))))

;;;; Setup & teardown

;;;###autoload
(defun elpaca-nix-setup ()
  "Detect Nix-provided packages, wire `:skip-if-nix', and merge lockfiles.
Call after `elpaca-wait' (once `elpaca-use-package-mode' is active) and
before `use-package' declarations are queued."
  (interactive)
  (let ((nix-dirs (elpaca-nix-package-dirs)))
    (setq elpaca-nix-packages nil)
    (dolist (entry nix-dirs)
      (let* ((pkg (car entry))
             (dir (cdr entry))
             (autoloads (expand-file-name (format "%s-autoloads" pkg) dir)))
        (push pkg elpaca-nix-packages)
        (cl-pushnew pkg elpaca-ignored-dependencies)
        (load autoloads t t)))
    (setq elpaca-nix-packages (nreverse elpaca-nix-packages)))
  (defalias 'use-package-normalize/:skip-if-nix #'elpaca-nix--use-package-normalize)
  (defalias 'use-package-handler/:skip-if-nix #'elpaca-nix--use-package-handler)
  (let* ((kws (delq :skip-if-nix use-package-keywords))
         (anchor (seq-find (lambda (kw)
                             (memq kw '(:elpaca :straight :vc :ensure :disabled)))
                           kws)))
    (setq use-package-keywords
          (if anchor
              (use-package-list-insert :skip-if-nix kws anchor)
            (cons :skip-if-nix kws))))
  (setq use-package-defaults
        (assq-delete-all :skip-if-nix use-package-defaults))
  (when elpaca-nix-skip-by-default
    (push '(:skip-if-nix t t) use-package-defaults))
  (advice-add 'elpaca-write-lock-file :around #'elpaca-nix--merge-lock-file)
  (when (called-interactively-p 'interactive)
    (message "elpaca-nix: detected %d Nix packages" (length elpaca-nix-packages))))

(defun elpaca-nix-unload-function ()
  "Remove advice and `use-package' wiring installed by `elpaca-nix-setup'."
  (advice-remove 'elpaca-write-lock-file #'elpaca-nix--merge-lock-file)
  (setq use-package-keywords (delq :skip-if-nix use-package-keywords)
        use-package-defaults (assq-delete-all :skip-if-nix use-package-defaults)
        elpaca-nix-packages nil)
  nil)

;;;; Lockfile verification

(defun elpaca-nix--vc-spec-to-order (name spec)
  "Convert a `:vc' SPEC plist for package NAME into an Elpaca order."
  (if (fboundp 'elpaca-use-package--vc-to-order)
      (elpaca-use-package--vc-to-order name spec)
    (let ((recipe (list :package (symbol-name name)
                        :repo (plist-get spec :url))))
      (when-let* ((branch (plist-get spec :branch)))
        (setq recipe (plist-put recipe :branch branch)))
      (when-let* ((main (plist-get spec :main-file)))
        (setq recipe (plist-put recipe :main main)))
      (when-let* ((lisp-dir (plist-get spec :lisp-dir)))
        (setq recipe (plist-put recipe :files
                                (list (concat (file-name-as-directory lisp-dir) "*.el")
                                      :defaults))))
      (cons name recipe))))

(defun elpaca-nix--parse-use-package (form)
  "Extract (PKG . (RECIPE . SKIP-IF-NIX)) from `use-package' FORM, or nil.
Returns nil when FORM disables installation via `:disabled', `:ensure nil',
or `:load-path' without an explicit non-nil installer keyword."
  (when (and (cadr form)
             (or (symbolp (cadr form)) (stringp (cadr form))))
    (let* ((name (use-package-as-symbol (cadr form)))
           (ensure 'default)
           (vc-spec nil)
           (disabled nil)
           (has-load-path nil)
           (skip elpaca-nix-skip-by-default))
      (dolist (group (use-package-split-when #'keywordp (cddr form)))
        (when (keywordp (car group))
          (let ((kw (car group))
                (vals (cdr group)))
            (pcase kw
              ((or :ensure :elpaca :straight)
               (setq ensure (if vals (car vals) t)))
              (:vc
               (setq vc-spec (car vals)))
              (:disabled
               (setq disabled (if vals (car vals) t)))
              (:load-path
               (setq has-load-path t))
              (:skip-if-nix
               (setq skip (if vals (car vals) t)))))))
      (unless disabled
        (when (eq ensure 'default)
          (setq ensure (if vc-spec
                           (elpaca-nix--vc-spec-to-order name vc-spec)
                         (not has-load-path))))
        (setq ensure (elpaca-nix--eval-quoted ensure))
        (when-let* ((order (cond
                            ((null ensure) nil)
                            ((or (eq ensure t) (eq (car-safe ensure) t)) name)
                            ((and (consp ensure) (keywordp (car ensure)))
                             (cons name ensure))
                            (t ensure)))
                    (parsed (elpaca-nix--parse-elpaca-order order)))
          (cons (car parsed) (cons (cadr parsed) skip)))))))

(defun elpaca-nix--parse-elpaca-order (order)
  "Extract (PKG . (RECIPE . nil)) from an `(elpaca ORDER ...)' form, or nil."
  (when (eq (car-safe order) 'quote)
    (setq order (cadr order)))
  (cond
   ((or (memq order '(t nil)) (keywordp order)) nil)
   ((eq order 'elpaca-order) (list 'elpaca nil nil))
   ((eq (car-safe order) '\`)
    (and (string-match-p "elpaca-order" (prin1-to-string order))
         (list 'elpaca nil nil)))
   (t
    (let* ((elpaca-order-functions nil)
           (norm (if (fboundp 'elpaca--normalize-order)
                     (ignore-errors (elpaca--normalize-order order))
                   order))
           (head (elpaca--first norm))
           (pkg (cond
                 ((keywordp head)
                  (or (plist-get norm :id)
                      (and (stringp (plist-get norm :package))
                           (intern (plist-get norm :package)))))
                 ((symbolp head) head)))
           (recipe (cond
                    ((keywordp head) (and (plistp norm) norm))
                    ((consp norm) (and (plistp (cdr norm)) (cdr norm))))))
      (when (and (symbolp pkg) (not (keywordp pkg)) (not (memq pkg '(t nil))))
        (list pkg recipe nil))))))

(defun elpaca-nix--read-forms (file)
  "Read every top-level Lisp form from FILE."
  (with-temp-buffer
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms)
      (while (progn
               (forward-comment (point-max))
               (not (eobp)))
        (push (read (current-buffer)) forms))
      (nreverse forms))))

(defun elpaca-nix--find-module-file (mod root)
  "Locate `MOD.el' under `elpaca-nix-module-directories' relative to ROOT."
  (locate-file (symbol-name mod)
               (mapcar (lambda (dir) (expand-file-name dir root))
                       elpaca-nix-module-directories)
               '(".el")))

(defun elpaca-nix--merge-decl (existing pkg recipe skip)
  "Merge declaration for PKG with RECIPE and SKIP into EXISTING alist."
  (if-let* ((prev (assq pkg existing)))
      (progn
        (when recipe
          (setcar (cdr prev) (elpaca-merge-plists (cadr prev) recipe)))
        (unless skip
          (setcar (cddr prev) nil))
        existing)
    (cons (list pkg recipe skip) existing)))

(defun elpaca-nix--declared-packages (init-file)
  "Walk INIT-FILE and its required local modules for package declarations.
Follows `(require \\='MOD)' forms found in `elpaca-nix-module-directories'.
Returns a deduplicated list of (PKG RECIPE SKIP-IF-NIX)."
  (let* ((root (file-name-directory (expand-file-name init-file)))
         (visited (make-hash-table :test #'equal))
         (queue (list (expand-file-name init-file)))
         decls)
    (cl-labels
        ((walk (form)
           (when (consp form)
             (pcase (car form)
               ('require
                (when-let* ((arg (cadr form))
                            ((eq (car-safe arg) 'quote))
                            (mod (cadr arg))
                            ((symbolp mod))
                            (mod-file (elpaca-nix--find-module-file mod root)))
                  (push mod-file queue)))
               ('use-package
                (when-let* ((parsed (elpaca-nix--parse-use-package form)))
                  (setq decls (elpaca-nix--merge-decl
                               decls (car parsed) (cadr parsed) (cddr parsed)))))
               ('elpaca
                (when-let* ((parsed (elpaca-nix--parse-elpaca-order (cadr form))))
                  (setq decls (elpaca-nix--merge-decl
                               decls (car parsed) (cadr parsed) nil))))
               ((or 'progn 'prog1 'eval-and-compile 'eval-when-compile)
                (mapc #'walk (cdr form)))
               ((or 'when 'unless 'if 'let 'let* 'with-eval-after-load)
                (mapc #'walk (cddr form)))))))
      (while queue
        (let ((file (pop queue)))
          (unless (gethash file visited)
            (puthash file t visited)
            (mapc #'walk (elpaca-nix--read-forms file))))))
    (nreverse decls)))

(defun elpaca-nix--recipe-drift (pkg config-recipe lock-recipe)
  "Return mismatch descriptions between CONFIG-RECIPE and LOCK-RECIPE for PKG."
  (let (errs)
    (dolist (key '(:host :repo :branch :tag))
      (let* ((cval (plist-get config-recipe key))
             (lval (plist-get lock-recipe key))
             (cnorm (elpaca--first cval))
             (lnorm (elpaca--first lval)))
        (when (and cnorm lnorm (not (equal lnorm cnorm)))
          (push (format "%s: config recipe %s=%S != lock %S"
                        pkg key cval lval)
                errs))))
    (nreverse errs)))

;;;###autoload
(defun elpaca-nix-check-lock (&optional init-file lock-file nix-pkgs)
  "Check LOCK-FILE against package declarations starting from INIT-FILE.
INIT-FILE defaults to `init.el' in `user-emacs-directory'; LOCK-FILE
defaults to `elpaca.lock' beside INIT-FILE.  NIX-PKGS is the list of
Nix-provided package symbols (defaulting to the names returned by
`elpaca-nix-package-dirs').

Return a plist (:declared N :failures LIST :stale LIST) where `:declared'
is the count of non-Nix-skipped declared packages, `:failures' is a list
of human-readable error strings, and `:stale' is a list of undeclared
Nix packages still present in LOCK-FILE.  When called interactively,
also report the result in the echo area."
  (interactive)
  (let* ((init (expand-file-name (or init-file "init.el") user-emacs-directory))
         (lock (expand-file-name (or lock-file "elpaca.lock")
                                 (file-name-directory init)))
         (nix (or nix-pkgs (mapcar #'car (elpaca-nix-package-dirs))))
         (decls (elpaca-nix--declared-packages init))
         (entries nil)
         (all-declared (mapcar #'car decls))
         (failures nil)
         (stale nil)
         (checked 0)
         (core-refs nil))
    (if (not (file-exists-p lock))
        (push (format "lockfile not found: %s" lock) failures)
      (condition-case err
          (setq entries (elpaca-nix--read-lock-file lock))
        (error
         (push (format "cannot read %s: %s"
                       (file-name-nondirectory lock)
                       (error-message-string err))
               failures))))
    (dolist (decl decls)
      (pcase-let* ((`(,pkg ,config-recipe ,skip-if-nix) decl)
                   (nix-skipped (and skip-if-nix (memq pkg nix)))
                   (entry (assq pkg entries)))
        (unless nix-skipped
          (cl-incf checked)
          (unless entry
            (push (format "%s: declared in config, missing from %s"
                          pkg (file-name-nondirectory lock))
                  failures)))
        (when entry
          (let ((lock-recipe (plist-get (cdr entry) :recipe)))
            (setq failures
                  (nconc (elpaca-nix--recipe-drift pkg config-recipe lock-recipe)
                         failures))))))
    (dolist (entry entries)
      (let* ((pkg (car entry))
             (recipe (plist-get (cdr entry) :recipe))
             (ref (plist-get recipe :ref))
             (repo (plist-get recipe :repo)))
        (unless (and (stringp ref)
                     (string-match-p "\\`[0-9a-f]\\{40\\}\\'" ref))
          (push (format "%s: lock entry :ref %S is not a 40-char commit SHA"
                        pkg ref)
                failures))
        (when (and elpaca-nix-emacs-mirror-repo
                   (equal (elpaca--first repo) elpaca-nix-emacs-mirror-repo))
          (cl-pushnew ref core-refs :test #'equal))
        (when (and (memq pkg nix) (not (memq pkg all-declared)))
          (push pkg stale))))
    (when (> (length core-refs) 1)
      (push (format "emacs-mirror :core entries have mismatched refs: %s"
                    (string-join (nreverse core-refs) ", "))
            failures))
    (setq failures (nreverse failures))
    (when (called-interactively-p 'interactive)
      (if failures
          (message "elpaca-nix: %d lockfile failure(s): %s"
                   (length failures) (car failures))
        (message "elpaca-nix: lockfile OK (%d declared packages)" checked)))
    (list :declared checked
          :failures failures
          :stale (nreverse stale))))

;;;###autoload
(defun elpaca-nix-check-lock-batch (&optional init-file lock-file)
  "Batch entry point for `elpaca-nix-check-lock'.
INIT-FILE and LOCK-FILE default to the first two entries of
`command-line-args-left' (after any leading `--'), or `init.el' and
`elpaca.lock' in the current directory.  Exits non-zero on failures."
  (when (equal (car command-line-args-left) "--")
    (pop command-line-args-left))
  (let* ((default-directory (expand-file-name default-directory))
         (user-emacs-directory default-directory)
         (init (or init-file (pop command-line-args-left) "init.el"))
         (lock (or lock-file (pop command-line-args-left) "elpaca.lock"))
         (res (elpaca-nix-check-lock init lock))
         (failures (plist-get res :failures))
         (stale (plist-get res :stale)))
    (when stale
      (message "lock-check: note: %d Nix-provided lock entries not declared here: %s"
               (length stale)
               (mapconcat #'symbol-name stale ", ")))
    (if failures
        (progn
          (dolist (msg failures)
            (message "lock-check: FAIL: %s" msg))
          (kill-emacs 1))
      (message "lock-check: ok (%d declared packages verified against %s)"
               (plist-get res :declared) (file-name-nondirectory lock)))))

(provide 'elpaca-nix)
;;; elpaca-nix.el ends here
