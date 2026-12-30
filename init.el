;;; init.el --- Main configuration -*- lexical-binding: t -*-

;; Copyright (C) 2026 Matthieu Petiteau
;; Author: Matthieu Petiteau <mpetiteau.pro@gmail.com>

;;; Commentary:
;; Personal Emacs configuration - fast and minimal.

;;; Code:

;;; Bootstrap

;; Add lisp/ to load path
(add-to-list 'load-path (expand-file-name "lisp" sw-config-directory))

;; Out of the config, see early-init.el
(with-file-modes #o700
  (make-directory user-emacs-directory t))

;; Before the packages, it makes loading them faster
(when sw-is-proot
  (require 'sw-proot))

;; Bootstrap elpaca and use-package
(require 'sw-elpaca)

;;; Personal info

(require 'sw-user)

;;; Core settings

(defconst sw-auto-save-directory
  (expand-file-name "emacs/auto-save/"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Where unsaved changes are kept, out of the projects.")

(use-package emacs
  :ensure nil
  :demand t
  :custom
  (user-full-name sw-full-name)
  (user-mail-address sw-email)

  ;; General behavior (startup settings in early-init.el)
  (ring-bell-function 'ignore)
  (use-short-answers t)
  (use-dialog-box nil)
  (confirm-kill-emacs 'y-or-n-p)

  ;; Files and backups
  (make-backup-files nil)
  ;; Temporary files are saved next to themselves: `pass edit' has a
  ;; password in one, in memory, that must not reach the disk.  The names of
  ;; the others are hashed, `recover-this-file' finds them
  (auto-save-file-name-transforms
   `((,(rx bos (or "/dev/shm/" (literal temporary-file-directory))) "\\&")
     (".*" ,sw-auto-save-directory sha1)))
  (create-lockfiles nil)
  (require-final-newline t)

  ;; Editing
  (indent-tabs-mode nil)
  (tab-width 4)
  (fill-column 100)
  (sentence-end-double-space nil)
  ;; Scrolling
  (scroll-margin 2)
  (scroll-conservatively 101)
  (scroll-preserve-screen-position t)
  (auto-window-vscroll nil)

  ;; Display
  (show-paren-delay 0)
  (indicate-empty-lines nil)
  (indicate-buffer-boundaries nil)

  ;; Performance
  ;; The most Linux lets a pipe hold (fs.pipe-max-size), asked for more it
  ;; leaves the pipe at 64KB
  (read-process-output-max (* 1024 1024))
  (process-adaptive-read-buffering nil)

  ;; Minibuffer
  (enable-recursive-minibuffers t)
  (minibuffer-depth-indicate-mode t)

  ;; Warnings
  (warning-suppress-types '((emacs) (comp)))
  (warning-suppress-log-types '((comp)))

  :config
  ;; Without it the rest of the config still loads
  (condition-case err
      (with-file-modes #o700
        (make-directory sw-auto-save-directory t))
    (file-error
     (display-warning 'sw-auto-save
                      (format "Unsaved changes are not kept: %s"
                              (error-message-string err)))))

  ;; Enable useful modes
  (delete-selection-mode 1)
  (column-number-mode 1)
  (electric-pair-mode 1)
  (global-auto-revert-mode 1)
  (pixel-scroll-precision-mode 1)
  (repeat-mode 1)
  (kill-ring-deindent-mode 1)

  ;; Deferred modes (via custom hooks from early-init.el)
  (add-hook 'sw-first-buffer-hook #'show-paren-mode)
  (add-hook 'sw-first-file-hook #'save-place-mode)
  (add-hook 'sw-first-file-hook #'recentf-mode)
  (add-hook 'sw-first-file-hook #'global-so-long-mode)

  ;; Disable blinking cursor
  (blink-cursor-mode -1)

  ;; Wrap lines in non-code modes
  (defun sw-wrap-lines ()
    "Wrap lines at words, keeping the indentation of each.
Not in YAML, whose mode derives from `text-mode' as those of prose do.
In Org the indentation is that of `org-indent-mode', which the prefix
of `visual-wrap-prefix-mode' would replace."
    (unless (derived-mode-p 'yaml-ts-mode)
      (visual-line-mode)
      (unless (derived-mode-p 'org-mode)
        (visual-wrap-prefix-mode))))
  ;; `text-mode-hook' is also run by the modes of Org, Markdown and mail
  (dolist (hook '(text-mode-hook
                  help-mode-hook
                  Info-mode-hook
                  eww-mode-hook))
    (add-hook hook #'sw-wrap-lines)))

;;; Garbage collection during idle time

(use-package gcmh
  ;; Not on the first buffer: a daemon shows none before its first frame, and
  ;; early-init.el leaves garbage collection off until then
  :hook (emacs-startup . gcmh-mode)
  :custom
  (gcmh-idle-delay 'auto)
  (gcmh-auto-idle-delay-factor 10)
  (gcmh-high-cons-threshold (* 64 1024 1024))
  :config
  ;; gcmh only manages the threshold, restore the default percentage
  ;; raised for startup in early-init.el
  (setq gc-cons-percentage 0.1))

;;; Custom file (keep init.el clean)

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file 'noerror 'nomessage))

;;; Sync shell PATH into Emacs

(use-package exec-path-from-shell
  ;; On Linux the PATH is usually right already when Emacs starts from a
  ;; login session. Probe one tool from the user's PATH and skip the
  ;; shell spawn when it is found. Extend the probe if another tool
  ;; goes missing.
  :when (or sw-is-mac (not (executable-find "rg")))
  :hook (sw-first-file . exec-path-from-shell-initialize)
  :custom
  ;; Login shell only, skip the interactive rc files: roughly halves
  ;; the shell spawn that delays the first file open
  (exec-path-from-shell-arguments '("-l"))
  :init
  ;; exec-path-from-shell refuses to run from a remote (Tramp) buffer.
  ;; If the first file visited is remote, the unguarded call signals an
  ;; error that aborts find-file-hook. Always import from a local dir.
  (defun sw--exec-path-from-shell-local (fn &rest args)
    (let ((default-directory temporary-file-directory))
      (apply fn args)))
  (advice-add 'exec-path-from-shell-initialize :around
              #'sw--exec-path-from-shell-local))

;;; Early dependencies

;; compat must be loaded from GNU ELPA, not the Emacs built-in shim,
;; since some packages (e.g. hl-todo) now require compat >= 31.0
(use-package compat :ensure (:wait t))

;; Transient needs to be updated before magit loads
(use-package transient :ensure (:wait t))

;;; Load modules

;; Wait for all queued packages to be installed before loading modules
(elpaca-wait)

(require 'sw-lib)
(require 'sw-theme)
(require 'sw-evil)
(require 'sw-modeline)
(require 'sw-completion)
(require 'sw-project)
(require 'sw-git)
(require 'sw-terminal)
(require 'sw-eat)
(require 'sw-tailscale)
(require 'sw-ivpn)
(require 'sw-dired)
(require 'sw-org)
(require 'sw-programming)
(require 'sw-eglot)
(require 'sw-tools)
(require 'sw-claude)
(require 'sw-claude-commit)
(require 'sw-workspaces)
(require 'sw-center)
(require 'sw-keybindings)
(require 'sw-dashboard)

;;; Dashboard setup

(sw-dashboard-setup)

;;; init.el ends here
