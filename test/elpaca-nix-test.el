;;; elpaca-nix-test.el --- ERT tests for elpaca-nix  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Rami Chowdhury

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

;; ERT test suite for `elpaca-nix'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'use-package-ensure)
(require 'elpaca-nix)

(defvar elpaca-nix-test--loaded-alpha nil)

(defmacro elpaca-nix-test--with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory while evaluating BODY."
  (declare (indent 1))
  `(let ((,var (make-temp-file "elpaca-nix-test-" t)))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,var t))))

(defmacro elpaca-nix-test--with-messages (var &rest body)
  "Collect formatted `message' strings in VAR (newest first) across BODY."
  (declare (indent 1))
  `(let (,var)
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (push (apply #'format fmt args) ,var))))
       ,@body)))

(defun elpaca-nix-test--capture-ensure (forms)
  "Macroexpand FORMS and return ((PKG . ENSURED-P) ...) in evaluation order."
  (let (ensured)
    (cl-letf (((symbol-function 'use-package-handler/:ensure)
               (lambda (name _kw ensure rest state)
                 (push (cons name (and ensure t)) ensured)
                 (use-package-process-keywords name rest state))))
      (mapc #'macroexpand forms))
    (nreverse ensured)))

(ert-deftest elpaca-nix-test/package-dirs-detects-and-filters ()
  "Verify `site-lisp/elpa' detection, ignored packages, and deduplication."
  (elpaca-nix-test--with-temp-dir dir
    (let* ((site-a (expand-file-name "store-a/share/emacs/site-lisp" dir))
           (site-b (expand-file-name "store-b/share/emacs/site-lisp" dir))
           (elpa-a (expand-file-name "elpa" site-a))
           (elpa-b (expand-file-name "elpa" site-b))
           (user-dir (expand-file-name "emacs.d" dir))
           (user-elpa (expand-file-name "elpa" user-dir)))
      (make-directory (expand-file-name "magit-20260101.1234" elpa-a) t)
      (make-directory (expand-file-name "compat-30.1.0.0" elpa-a) t)
      (make-directory (expand-file-name "pre-pkg-1.0pre1" elpa-a) t)
      ;; Package descriptor `*-pkg.el' resolves packages with non-numeric versions,
      ;; including direct `(define-package ...)' fallback when `package-load-descriptor' is nil,
      ;; and falls back to the directory regex when `*-pkg.el' is malformed.
      (let ((unstable-dir (expand-file-name "elpaca-pkg-0-unstable-2025-11-06" elpa-a))
            (fallback-dir (expand-file-name "fallback-custom-ver" elpa-a))
            (bad-pkg-dir (expand-file-name "bad-pkg-1.0" elpa-a)))
        (make-directory unstable-dir t)
        (write-region "(define-package \"elpaca-pkg\" \"20251106.0\" \"Test\")\n"
                      nil (expand-file-name "elpaca-pkg-pkg.el" unstable-dir) nil 'silent)
        (make-directory fallback-dir t)
        (write-region "(define-package \"fallback-pkg\" \"1.0\" \"Fallback\")\n"
                      nil (expand-file-name "fallback-pkg-pkg.el" fallback-dir) nil 'silent)
        (make-directory bad-pkg-dir t)
        (write-region "(not-a-define-package\n"
                      nil (expand-file-name "bad-pkg-pkg.el" bad-pkg-dir) nil 'silent))
      ;; Hidden directories, unversioned directories, regular files, and non-`site-lisp' `elpa/' are ignored.
      (make-directory (expand-file-name ".hidden-1.0" elpa-a) t)
      (make-directory (expand-file-name "no-version-dir" elpa-a) t)
      (write-region "" nil (expand-file-name "bogus-1.0.sig" elpa-a) nil 'silent)
      (make-directory (expand-file-name "magit-20260202.5678" elpa-b) t)
      (make-directory (expand-file-name "vertico-2.0" elpa-b) t)
      (make-directory (expand-file-name "evil-1.15.0" user-elpa) t)
      (let* ((load-path (list nil user-dir user-elpa site-a elpa-a site-b))
             (found (elpaca-nix-package-dirs)))
        (should (equal (mapcar #'car found)
                       '(bad-pkg elpaca-pkg fallback-pkg magit pre-pkg vertico)))
        (should (equal (alist-get 'magit found)
                       (expand-file-name "magit-20260101.1234" elpa-a))))
      ;; `elpaca-nix-ignored-packages' controls which Nix packages are skipped.
      (let* ((load-path (list site-a site-b))
             (elpaca-nix-ignored-packages '(vertico))
             (found (elpaca-nix-package-dirs)))
        (should (equal (mapcar #'car found)
                       '(bad-pkg compat elpaca-pkg fallback-pkg magit pre-pkg)))))))

(ert-deftest elpaca-nix-test/setup-macroexpand-and-unload ()
  "Verify `elpaca-nix-setup', `:skip-if-nix' defaults, and unload cleanup."
  (elpaca-nix-test--with-temp-dir dir
    (let* ((site-a (expand-file-name "a/site-lisp" dir))
           (site-b (expand-file-name "b/site-lisp" dir))
           (pkg-a (expand-file-name "elpa/alpha-pkg-1.0" site-a))
           (pkg-b (expand-file-name "elpa/beta-pkg-2.0" site-b))
           autoloaded)
      (make-directory pkg-a t)
      (make-directory pkg-b t)
      (write-region ";;; -*- lexical-binding: t; -*-\n(setq elpaca-nix-test--loaded-alpha t)\n"
                    nil (expand-file-name "alpha-pkg-autoloads.el" pkg-a) nil 'silent)
      (let ((had-advice (advice-member-p #'elpaca-nix--merge-lock-file 'elpaca-write-lock-file))
            (elpaca-nix-packages '(stale-pkg))
            (elpaca-ignored-dependencies (copy-sequence elpaca-ignored-dependencies))
            (use-package-keywords (copy-sequence use-package-keywords))
            (use-package-defaults (copy-sequence use-package-defaults))
            (use-package-always-ensure t)
            (use-package-expand-minimally t)
            (elpaca-nix-test--loaded-alpha nil))
        (unwind-protect
            (progn
              (let ((load-path (list site-a site-b)))
                (elpaca-nix-setup))
              (setq autoloaded elpaca-nix-test--loaded-alpha)
              ;; Forward order and stale entry cleared on re-run.
              (should (equal elpaca-nix-packages '(alpha-pkg beta-pkg)))
              (should autoloaded)
              (should (memq 'alpha-pkg elpaca-ignored-dependencies))
              (should (memq 'beta-pkg elpaca-ignored-dependencies))
              ;; `:skip-if-nix' registered strictly before `:ensure'.
              (should (< (seq-position use-package-keywords :skip-if-nix)
                         (seq-position use-package-keywords :ensure)))
              ;; Re-running under narrower `load-path' drops removed Nix packages.
              (let ((load-path (list site-a)))
                (elpaca-nix-setup))
              (should (equal elpaca-nix-packages '(alpha-pkg)))
              ;; Verify actual `use-package' normalization + handler dispatch.
              (should (equal (elpaca-nix-test--capture-ensure
                              '((use-package alpha-pkg)
                                (use-package alpha-pkg :skip-if-nix)
                                (use-package alpha-pkg :skip-if-nix nil)
                                (use-package alpha-pkg :skip-if-nix (progn nil))
                                (use-package beta-pkg)
                                (use-package foo-feat :ensure alpha-pkg)
                                (use-package foo-pin :ensure (alpha-pkg :pin "melpa"))))
                             '((alpha-pkg . nil)
                               (alpha-pkg . nil)
                               (alpha-pkg . t)
                               (alpha-pkg . t)
                               (beta-pkg . t)
                               (foo-feat . nil)
                               (foo-pin . nil))))
              ;; Nested list-wrapped, quoted, and backquoted recipe targets also resolve.
              (dolist (plist '((:ensure ((alpha-pkg :host github :repo "o/a")))
                               (:elpaca `(alpha-pkg :host github :repo "o/a"))
                               (:straight (alpha-pkg :host github :repo "o/a"))))
                (should (eq (elpaca-nix--target-package 'foo plist) 'alpha-pkg)))
              ;; Handler clears `:elpaca' and `:straight' when present and skips `:vc' via `:ensure nil'.
              (let ((elpaca-nix-packages '(alpha-pkg))
                    captured)
                (cl-letf (((symbol-function 'use-package-process-keywords)
                           (lambda (_name rest _state) (setq captured rest))))
                  (elpaca-nix--use-package-handler
                   'foo-el :skip-if-nix t '(:elpaca alpha-pkg :ensure t) nil)
                  (should-not (or (plist-get captured :ensure) (plist-get captured :elpaca)))
                  (elpaca-nix--use-package-handler
                   'foo-st :skip-if-nix t '(:straight alpha-pkg) nil)
                  (should-not (plist-get captured :straight))
                  (should (plist-member captured :ensure))
                  (should-not (plist-get captured :ensure))))
              ;; Multiple arguments to `:skip-if-nix' must fail normalization.
              (should-error (elpaca-nix--use-package-normalize 'alpha-pkg :skip-if-nix '(t nil)))
              ;; Setup anchors before earliest of `(:elpaca :straight :vc :ensure :disabled)',
              ;; and prepends when none of those anchors exist.
              (let ((use-package-keywords (list :config :elpaca :ensure))
                    (use-package-defaults (copy-sequence use-package-defaults))
                    (load-path (list site-a)))
                (elpaca-nix-setup)
                (should (equal (seq-take use-package-keywords 2) '(:config :skip-if-nix))))
              (let ((use-package-keywords (list :config :init))
                    (use-package-defaults (copy-sequence use-package-defaults))
                    (load-path (list site-a)))
                (elpaca-nix-setup)
                (should (eq (car use-package-keywords) :skip-if-nix)))
              ;; Setup works even when `:ensure' is not in `use-package-keywords'.
              (let ((use-package-keywords (delq :ensure (copy-sequence use-package-keywords)))
                    (use-package-defaults (assq-delete-all :ensure (copy-sequence use-package-defaults)))
                    (load-path (list site-a)))
                (elpaca-nix-setup)
                (should (memq :skip-if-nix use-package-keywords))
                (should (macroexpand '(use-package alpha-pkg))))
              ;; Interactive `elpaca-nix-setup' reports detected package count.
              (let ((load-path (list site-a))
                    (noninteractive nil))
                (elpaca-nix-test--with-messages msgs
                  (call-interactively #'elpaca-nix-setup)
                  (should (member "elpaca-nix: detected 1 Nix packages" msgs))))
              ;; With `elpaca-nix-skip-by-default' nil, only explicit `:skip-if-nix t' skips.
              (let ((elpaca-nix-skip-by-default nil)
                    (load-path (list site-a)))
                (elpaca-nix-setup)
                (should-not (assq :skip-if-nix use-package-defaults))
                (should (equal (elpaca-nix-test--capture-ensure
                                '((use-package alpha-pkg)
                                  (use-package alpha-pkg :skip-if-nix t)))
                               '((alpha-pkg . t)
                                 (alpha-pkg . nil)))))
              ;; `elpaca-nix-unload-function' removes advice, keyword, default, and state.
              (should-not (elpaca-nix-unload-function))
              (should-not (advice-member-p #'elpaca-nix--merge-lock-file 'elpaca-write-lock-file))
              (should-not (memq :skip-if-nix use-package-keywords))
              (should-not (assq :skip-if-nix use-package-defaults))
              (should-not elpaca-nix-packages))
          (if had-advice
              (advice-add 'elpaca-write-lock-file :around #'elpaca-nix--merge-lock-file)
            (advice-remove 'elpaca-write-lock-file #'elpaca-nix--merge-lock-file)))))))

(ert-deftest elpaca-nix-test/merge-lock-file-preserves-unqueued-and-handles-empty ()
  "Verify lockfile read validation, merge preservation, UTF-8, and error tolerance."
  (elpaca-nix-test--with-temp-dir dir
    (let* ((lock (expand-file-name "elpaca.lock" dir))
           (missing (expand-file-name "missing.lock" dir))
           (seed '((alpha :source "lockfile — utf8" :recipe (:repo "a" :ref "111"))
                   (zeta :source "lockfile" :recipe (:repo "z" :ref "999"))))
           (write-seed (lambda (path _elpacas)
                         (with-temp-file path (pp seed (current-buffer))))))
      ;; Missing or comment-only lockfiles return nil.
      (should-not (elpaca-nix--read-lock-file missing))
      (write-region ";; comment only\n   \n" nil lock nil 'silent)
      (should-not (elpaca-nix--read-lock-file lock))
      ;; Trailing forms, non-symbol keys, and non-plist entry values signal an error.
      (dolist (bad '("((alpha :recipe (:repo \"a\"))) (extra)\n"
                     "((\"bad-key\" :recipe (:repo \"a\")))\n"
                     "((alpha . \"not-a-plist\"))\n"))
        (write-region bad nil lock nil 'silent)
        (should-error (elpaca-nix--read-lock-file lock)))
      ;; Corrupt or empty pre-existing lockfile does not block FN, and full rewrite logs no "Kept" note.
      (dolist (initial '("(broken\n" ""))
        (write-region initial nil lock nil 'silent)
        (elpaca-nix--merge-lock-file write-seed lock))
      (elpaca-nix-test--with-messages msgs
        (elpaca-nix--merge-lock-file write-seed lock)
        (should-not msgs))
      ;; End-to-end `elpaca-write-lock-file' advice preserves UTF-8 unqueued entries, sorts, and logs.
      (let* ((repo-dir (expand-file-name "beta-repo" dir))
             (had-advice (advice-member-p #'elpaca-nix--merge-lock-file 'elpaca-write-lock-file))
             (default-directory dir)
             (elpaca-lock-file-functions nil)
             struct)
        (make-directory repo-dir t)
        (should (= 0 (call-process "git" nil nil nil "-C" repo-dir "init" "-q")))
        (should (= 0 (call-process "git" nil nil nil "-C" repo-dir
                                   "-c" "user.name=Test" "-c" "user.email=test@example.com"
                                   "commit" "--allow-empty" "-q" "-m" "init")))
        (require 'elpaca-git nil t)
        (setq struct (if (fboundp 'elpaca<-source-dir)
                         (elpaca<--create :id 'beta :package "beta"
                                          :recipe '(:repo "b" :type git)
                                          :source-dir repo-dir)
                       (elpaca<--create :id 'beta :package "beta"
                                        :recipe '(:repo "b")
                                        :repo-dir repo-dir)))
        (advice-add 'elpaca-write-lock-file :around #'elpaca-nix--merge-lock-file)
        (unwind-protect
            (elpaca-nix-test--with-messages msgs
              (elpaca-write-lock-file lock (list (cons 'beta struct)))
              (let ((merged (elpaca-nix--read-lock-file lock)))
                (should (equal (mapcar #'car merged) '(alpha beta zeta)))
                (should (equal (plist-get (alist-get 'alpha merged) :source) "lockfile — utf8"))
                (should (string-match-p
                         "\\`[0-9a-f]\\{40\\}\\'"
                         (plist-get (plist-get (alist-get 'beta merged) :recipe) :ref)))
                (should (member "Kept 2 lock entries not queued here: alpha, zeta" msgs))))
          (unless had-advice
            (advice-remove 'elpaca-write-lock-file #'elpaca-nix--merge-lock-file)))))))

(ert-deftest elpaca-nix-test/check-lock-clean-order-forms-and-module-dirs ()
  "Verify clean pass, order variants, custom module dirs, cycles, and errors."
  (elpaca-nix-test--with-temp-dir dir
    (let* ((lisp-dir (expand-file-name "lisp" dir))
           (mod-dir (expand-file-name "modules" dir))
           (init (expand-file-name "init.el" dir))
           (mod-a (expand-file-name "+a.el" lisp-dir))
           (mod-b (expand-file-name "+b.el" mod-dir))
           (lock (expand-file-name "elpaca.lock" dir))
           (sha (make-string 40 ?d))
           (elpaca-nix-module-directories '("lisp" "modules")))
      (make-directory lisp-dir t)
      (make-directory mod-dir t)
      (with-temp-file init
        (insert "nil\n"
                "(require '+a)\n"
                "(require '+b)\n"
                "(elpaca `(,@elpaca-order))\n"
                "(elpaca elpaca-order)\n"
                "(elpaca `(other-var))\n"
                "(elpaca t)\n"
                "(elpaca :bad-order)\n"
                "(elpaca nil (message \"barrier\"))\n"
                "(elpaca 'quoted-sym)\n"
                "(elpaca (direct-pkg :host github :repo (\"o/direct\" . \"dir\")))\n"
                "(elpaca (:package \"kw-pkg\" :id kw-pkg :host github :repo \"o/kw\"))\n"
                "(elpaca (:package \"kw-only\" :repo \"o/kwo\"))\n"
                "(require '+dir-mod)\n"
                "(progn (use-package progn-pkg))\n"
                "(prog1 (use-package prog1-pkg))\n"
                "(eval-and-compile (use-package eac-pkg))\n"
                "(eval-when-compile (use-package ewc-pkg))\n"
                "(when t (use-package when-pkg))\n"
                "(unless nil (use-package unless-pkg))\n"
                "(if t (use-package if-then-pkg) (use-package if-else-pkg))\n"
                "(let ((x 1)) (use-package let-pkg))\n"
                "(let* ((x 1)) (use-package let-star-pkg))\n"
                "(with-eval-after-load 'foo (use-package weal-pkg))\n"
                "(defun my-helper () (use-package ignored-in-defun))\n"
                "(quote (use-package ignored-in-quote))\n"
                "(use-package bare-end :ensure)\n"
                "(use-package feat-sym :ensure real-sym)\n"
                "(use-package feat-qsym :ensure 'real-qsym)\n"
                "(use-package feat-bq :ensure `(bq-sym :host github :repo \"o/bq\"))\n"
                "(use-package feat-id :ensure (real-id :host github :repo \"o/id\"))\n"
                "(use-package feat-elpaca :elpaca (elpaca-id :host github :repo \"o/el\"))\n"
                "(use-package feat-straight :straight (straight-id :host github :repo \"o/st\"))\n"
                "(use-package vc-pkg :vc (:url \"https://example.com/vc\" :branch \"main\" :main-file \"vc.el\" :lisp-dir \"lisp\"))\n"
                "(use-package vc-pkg :after foo)\n"
                "(use-package vc-overridden :vc (:url \"https://example.com/ignored\") :ensure (:repo \"o/vc-override\"))\n"
                "(use-package vc-skipped :vc (:url \"https://example.com/skip\") :ensure nil)\n"
                "(use-package mixed-disable :elpaca bar :ensure nil)\n"
                "(use-package \"str-pkg\")\n"
                "(use-package disabled-pkg :disabled)\n"
                "(use-package enabled-explicit :disabled nil)\n"
                "(use-package local-pkg :load-path \"lisp/\")\n"
                "(use-package local-ensured :load-path \"lisp/\" :ensure t)\n"
                "(use-package builtin-pkg :ensure nil)\n"
                ";; trailing comment after last form\n"))
      (make-directory (expand-file-name "+dir-mod.el" lisp-dir) t)
      (with-temp-file mod-a
        (insert "(require '+b)\n"
                "(use-package mod-a-pkg)\n"))
      (with-temp-file mod-b
        (insert "(require '+a)\n"
                "(use-package mod-b-pkg)\n"))
      (with-temp-file lock
        (pp `(,@(mapcar (lambda (pkg) `(,pkg :recipe (:repo "o/pkg" :ref ,sha)))
                        '(quoted-sym progn-pkg prog1-pkg eac-pkg ewc-pkg
                          when-pkg unless-pkg if-then-pkg if-else-pkg let-pkg
                          let-star-pkg weal-pkg bare-end real-sym real-qsym
                          str-pkg enabled-explicit local-ensured mod-a-pkg mod-b-pkg))
              (elpaca :recipe (:repo "https://github.com/progfolio/elpaca.git" :ref ,sha))
              (direct-pkg :recipe (:host github :repo ("o/direct" . "dir") :ref ,sha))
              (kw-pkg :recipe (:host github :repo "o/kw" :ref ,sha))
              (kw-only :recipe (:repo "o/kwo" :ref ,sha))
              (bq-sym :recipe (:host github :repo "o/bq" :ref ,sha))
              (real-id :recipe (:host github :repo "o/id" :ref ,sha))
              (elpaca-id :recipe (:host github :repo "o/el" :ref ,sha))
              (straight-id :recipe (:host github :repo "o/st" :ref ,sha))
              (vc-pkg :recipe (:repo "https://example.com/vc" :branch "main" :ref ,sha))
              (vc-overridden :recipe (:repo "o/vc-override" :ref ,sha))
              (core-a :recipe (:repo "https://github.com/emacs-mirror/emacs" :ref ,sha))
              (core-b :recipe (:repo ("https://github.com/emacs-mirror/emacs" . "lisp") :ref ,sha)))
            (current-buffer)))
      (cl-letf (((symbol-function 'elpaca-nix-package-dirs) #'ignore))
        (let ((res (elpaca-nix-check-lock init lock nil)))
          (should (= (plist-get res :declared) 30))
          (should-not (plist-get res :failures))
          (should-not (plist-get res :stale)))
        ;; Non-interactive default `nil' args resolve `init.el' and `elpaca.lock' via `user-emacs-directory',
        ;; and relative `lock-file' resolves beside `init-file'.
        (let ((user-emacs-directory dir))
          (should (= (plist-get (elpaca-nix-check-lock) :declared) 30))
          (should-not (plist-get (elpaca-nix-check-lock init "elpaca.lock") :failures)))
        ;; Interactive `elpaca-nix-check-lock' reports success in echo area.
        (let ((user-emacs-directory dir)
              (noninteractive nil))
          (elpaca-nix-test--with-messages msgs
            (call-interactively #'elpaca-nix-check-lock)
            (should (member "elpaca-nix: lockfile OK (30 declared packages)" msgs))))
        ;; Batch runner defaults to `init.el' and `elpaca.lock' when no args are given,
        ;; and also parses `--' positional args.
        (dolist (args (list nil (list "--" init lock)))
          (let ((default-directory dir)
                (command-line-args-left args)
                (exit-code nil))
            (cl-letf (((symbol-function 'kill-emacs) (lambda (&optional code) (setq exit-code code))))
              (elpaca-nix-test--with-messages msgs
                (elpaca-nix-check-lock-batch)
                (should-not exit-code)
                (should (seq-some (lambda (m) (string-match-p "ok (30 declared" m)) msgs)))))))
      ;; Fallback order parsing without `elpaca--normalize-order' handles keyword-first orders
      ;; and rejects invalid order forms.
      (cl-letf (((symbol-function 'elpaca--normalize-order) nil))
        (should (equal (elpaca-nix--parse-elpaca-order '(:package "kw-only" :repo "o/k"))
                       '(kw-only (:package "kw-only" :repo "o/k") nil)))
        (dolist (bad '(t :bad `(other)))
          (should-not (elpaca-nix--parse-elpaca-order bad))))
      ;; Empty lockfile reports missing declared packages rather than crashing.
      (write-region "" nil lock nil 'silent)
      (let ((res (elpaca-nix-check-lock init lock nil)))
        (should (seq-some (lambda (s) (string-match-p "declared in config, missing" s))
                          (plist-get res :failures))))
      ;; `:vc' conversion also delegates to `elpaca-use-package--vc-to-order' when defined.
      (cl-letf (((symbol-function 'elpaca-use-package--vc-to-order)
                 (lambda (name spec) (list name :repo (plist-get spec :url) :tag "v1"))))
        (should (equal (elpaca-nix--vc-spec-to-order 'delegated '(:url "https://example.com/d"))
                       '(delegated :repo "https://example.com/d" :tag "v1"))))
      ;; Order parsing delegates to `elpaca--normalize-order' when defined.
      (cl-letf (((symbol-function 'elpaca--normalize-order)
                 (lambda (order)
                   (if (keywordp (car-safe order))
                       order
                     (append (list :package (symbol-name (elpaca--first order))
                                   :id (elpaca--first order))
                             (cdr-safe order))))))
        (should (equal (elpaca-nix--parse-elpaca-order '(norm-pkg :host github :repo "o/n"))
                       '(norm-pkg (:package "norm-pkg" :id norm-pkg :host github :repo "o/n") nil)))
        (should (equal (elpaca-nix--parse-elpaca-order '(:package "kw-only" :repo "o/k"))
                       '(kw-only (:package "kw-only" :repo "o/k") nil))))
      ;; Invalid lockfile reports a structured failure instead of signaling.
      (with-temp-file lock
        (insert "not-an-alist\n"))
      (let ((res (elpaca-nix-check-lock init lock nil)))
        (should (seq-some (lambda (s) (string-match-p "cannot read" s))
                          (plist-get res :failures))))
      ;; Missing lockfile reports a clear failure.
      (delete-file lock)
      (let ((res (elpaca-nix-check-lock init lock nil)))
        (should (seq-some (lambda (s) (string-match-p "lockfile not found:" s))
                          (plist-get res :failures))))
      ;; Malformed Lisp in a required file must signal an error rather than pass silently.
      (with-temp-file mod-b
        (insert "(use-package broken\n"))
      (should-error (elpaca-nix-check-lock init lock nil)))))

(ert-deftest elpaca-nix-test/check-lock-reports-drift-and-nix-rules ()
  "Verify missing entries, recipe drift, SHA pins, core refs, and `:stale'."
  (elpaca-nix-test--with-temp-dir dir
    (let* ((lisp-dir (expand-file-name "lisp" dir))
           (init (expand-file-name "init.el" dir))
           (sub (expand-file-name "+sub.el" lisp-dir))
           (lock (expand-file-name "elpaca.lock" dir))
           (sha-a (make-string 40 ?a))
           (sha-b (make-string 40 ?b))
           (sha-c (make-string 40 ?c)))
      (make-directory lisp-dir t)
      (with-temp-file init
        (insert "(require '+sub)\n"
                "(use-package good :ensure (:host github :repo \"o/good\"))\n"
                ;; Declared & Nix-skipped, absent from lockfile: allowed on Nix host.
                "(use-package nix-absent :skip-if-nix)\n"
                ;; Declared & Nix-skipped, present in lockfile: NOT stale, and recipe still checked.
                "(use-package nix-locked-ok :skip-if-nix)\n"
                "(use-package nix-locked-drift :ensure (:host github :repo \"o/new-nix\"))\n"
                ;; Explicit `:skip-if-nix nil' on any block keeps it required in lockfile.
                "(use-package nix-kept :skip-if-nix nil)\n"
                "(use-package nix-kept-merged :skip-if-nix)\n"
                "(use-package nix-kept-merged :skip-if-nix nil)\n"
                "(use-package missing)\n"
                "(use-package drift :ensure (:host github :repo \"o/new\" :branch \"main\" :tag \"v2\"))\n"
                "(use-package drift :ensure (:repo (\"o/new\" . \"dir\")))\n"
                "(use-package host-drift :ensure (:host gitlab :repo \"o/h\"))\n"))
      (with-temp-file sub
        (insert "(use-package from-sub :ensure (:host github :repo \"o/sub\"))\n"))
      (with-temp-file lock
        (pp `((good :recipe (:host github :repo "o/good" :ref ,sha-a))
              (nix-locked-ok :recipe (:host github :repo "o/nix" :ref ,sha-a))
              (nix-locked-drift :recipe (:host github :repo "o/old-nix" :ref ,sha-a))
              (undeclared-nix :recipe (:host github :repo "o/stale" :ref ,sha-a))
              (drift :recipe (:host github :repo ("o/old" . "dir") :branch "master" :tag "v1" :ref ,sha-a))
              (host-drift :recipe (:host github :repo "o/h" :ref ,(make-string 40 ?g)))
              (from-sub :recipe (:host github :repo "o/sub" :ref "short"))
              (core1 :recipe (:repo "https://github.com/emacs-mirror/emacs" :ref ,sha-b))
              (core2 :recipe (:repo ("https://github.com/emacs-mirror/emacs" . "emacs") :ref ,sha-c)))
            (current-buffer)))
      (let* ((res (elpaca-nix-check-lock
                   init lock
                   '(nix-absent nix-locked-ok nix-locked-drift nix-kept nix-kept-merged undeclared-nix)))
             (failures (plist-get res :failures))
             (stale (plist-get res :stale)))
        (should (= (plist-get res :declared) 7))
        ;; Only genuinely undeclared Nix lock entries are reported as `:stale'.
        (should (equal stale '(undeclared-nix)))
        (should-not (seq-some (lambda (s) (string-match-p "nix-absent:" s)) failures))
        (dolist (pat '("nix-locked-drift: config recipe"
                       "nix-kept: declared"
                       "nix-kept-merged: declared"
                       "missing: declared"
                       "drift: config recipe :repo"
                       "drift: config recipe :branch"
                       "drift: config recipe :tag"
                       "host-drift: config recipe :host"
                       "host-drift: lock entry"
                       "from-sub: lock entry"
                       "mismatched refs"))
          (should (seq-some (lambda (s) (string-match-p pat s)) failures))))
      ;; Interactive `elpaca-nix-check-lock' reports failure count in echo area.
      (let ((user-emacs-directory dir)
            (noninteractive nil))
        (elpaca-nix-test--with-messages msgs
          (call-interactively #'elpaca-nix-check-lock)
          (should (seq-some (lambda (m) (string-match-p "lockfile failure(s):" m)) msgs))))
      ;; Disabling `elpaca-nix-emacs-mirror-repo' skips the core-ref mismatch check.
      (let* ((elpaca-nix-emacs-mirror-repo nil)
             (res (elpaca-nix-check-lock init lock nil)))
        (should-not (seq-some (lambda (s) (string-match-p "mismatched refs" s))
                              (plist-get res :failures))))
      ;; Batch runner exits 1 on failures and notes stale Nix entries.
      (let (exit-code)
        (cl-letf (((symbol-function 'elpaca-nix-package-dirs)
                   (lambda () '((undeclared-nix . "/nix/store/x"))))
                  ((symbol-function 'kill-emacs) (lambda (&optional code) (setq exit-code code))))
          (elpaca-nix-test--with-messages msgs
            (elpaca-nix-check-lock-batch init lock)
            (should (eql exit-code 1))
            (should (seq-some (lambda (m) (string-match-p "undeclared-nix" m)) msgs))))))))

(provide 'elpaca-nix-test)
;;; elpaca-nix-test.el ends here
