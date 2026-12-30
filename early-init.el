;;; early-init.el --- Early initialization -*- lexical-binding: t -*-

;; Copyright (C) 2026 Matthieu Petiteau
;; Author: Matthieu Petiteau <mpetiteau.pro@gmail.com>

;;; Commentary:
;; This file is loaded before init.el, before package and UI initialization.
;; Use it for performance-critical settings that must be set early.

;;; Code:

;;; System detection (available early for font/frame setup)

(defconst sw-is-linux (eq system-type 'gnu/linux))
(defconst sw-is-mac (eq system-type 'darwin))
(defconst sw-is-proot
  (string-search "PRoot" (or operating-system-release ""))
  "Non-nil in a PRoot container, as those of Termux on Android.
Each system call goes through PRoot there: files and processes are slow.")

;;; Directories

(defconst sw-config-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory of this config, for the files that git tracks.")

;; What Emacs and its packages write goes out of the config: the packages, the
;; native code, the grammars and custom.el all run at startup, and git would not
;; show a change to them.  A sandboxed session that works on the config could
;; leave code there, and read the history of Emacs.
(setq user-emacs-directory
      (expand-file-name "emacs/" (or (getenv "XDG_DATA_HOME")
                                     "~/.local/share")))
(when (featurep 'native-compile)
  (startup-redirect-eln-cache "eln-cache"))
;; Emacs set these already, from the directory it had before
(setq auto-save-list-file-prefix
      (expand-file-name "auto-save-list/.saves-" user-emacs-directory)
      abbrev-file-name (expand-file-name "abbrev_defs" user-emacs-directory)
      package-user-dir (expand-file-name "elpa" user-emacs-directory)
      package-quickstart-file (expand-file-name "package-quickstart.el"
                                                user-emacs-directory))

;;; Custom initialization hooks
;; These hooks allow deferring initialization until truly needed.
;; Use (add-hook 'sw-first-input-hook #'some-mode) in use-package :hook blocks.

(defvar sw-first-input-hook nil
  "Transient hook run before the first user input.")

(defvar sw-first-file-hook nil
  "Transient hook run before the first file is opened.")

(defvar sw-first-buffer-hook nil
  "Transient hook run before the first buffer switch.")

(defun sw--run-each (hook)
  "Run the functions of HOOK, those after one that fails too."
  (run-hook-wrapped
   hook
   (lambda (function)
     (condition-case-unless-debug err
         (funcall function)
       (error (message "%s: %S failed: %S" hook function err)))
     ;; Go on to the next
     nil)))

(defun sw--run-first-input ()
  "Run `sw-first-input-hook' once then remove trigger."
  (when sw-first-input-hook
    (sw--run-each 'sw-first-input-hook)
    (setq sw-first-input-hook nil)
    (remove-hook 'pre-command-hook #'sw--run-first-input)))

(defun sw--run-first-file (&rest _)
  "Run `sw-first-file-hook' once then remove trigger."
  (when sw-first-file-hook
    (advice-remove 'after-find-file #'sw--run-first-file)
    (sw--run-each 'sw-first-file-hook)
    (setq sw-first-file-hook nil)))

(defun sw--run-first-buffer (&rest _)
  "Run `sw-first-buffer-hook' once then remove trigger."
  (when sw-first-buffer-hook
    (sw--run-each 'sw-first-buffer-hook)
    (setq sw-first-buffer-hook nil)
    (remove-hook 'window-buffer-change-functions #'sw--run-first-buffer)))

(add-hook 'emacs-startup-hook
          (lambda ()
            (add-hook 'pre-command-hook #'sw--run-first-input)
            (add-hook 'window-buffer-change-functions #'sw--run-first-buffer)))

;; `after-find-file' sets the mode of a file, then runs `find-file-hook'.
;; The modes of `sw-first-file-hook' act on both, so they have to be on
;; before it.  `after-init-hook' comes before the files of the command line
;; are opened, `emacs-startup-hook' after.
(add-hook 'after-init-hook
          (lambda ()
            (advice-add 'after-find-file :before #'sw--run-first-file)))

;; Increase gc threshold during startup for faster loading
;; gcmh-mode (loaded in init.el) handles GC during idle time
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

;; Prevent package.el from auto-initializing
(setq package-enable-at-startup nil)

;; Disable expensive GUI elements early
(setq inhibit-startup-screen t
      initial-scratch-message nil
      initial-major-mode 'fundamental-mode)

;; Disable GUI elements before they load
(setq default-frame-alist
      (append '((menu-bar-lines . 0)
                (tool-bar-lines . 0)
                (vertical-scroll-bars)
                (horizontal-scroll-bars)
                (internal-border-width . 0)
                (fullscreen . maximized))
              default-frame-alist))

;;; Font management

;; Primary font family (set early, before display is available)
(defvar sw-font-family (if sw-is-mac "Monaco" "MonacoB")
  "Primary monospace font for code and default text.")

;; Fallback font lists (resolved after display is available)
(defvar sw-font-symbol-fallbacks
  '("Symbola" "Apple Symbols" "Noto Sans Symbols" "Noto Sans Symbols 2")
  "Fallback list for symbol font.")

(defvar sw-font-emoji-fallbacks
  (if sw-is-mac
      '("Apple Color Emoji")
    '("Noto Color Emoji" "Noto Emoji" "Segoe UI Emoji"))
  "Fallback list for emoji font.")

(defvar sw-font-block-fallbacks '("Menlo" "DejaVu Sans Mono")
  "Fallback list for block elements font.
Monospace fonts that have all of them, with a cell as wide as that of
the primary font.")

(defvar sw-font-symbol nil
  "Font for mathematical and technical symbols. Set after init.")

(defvar sw-font-emoji nil
  "Font for emoji characters. Set after init.")

(defvar sw-font-block nil
  "Font for block elements, the bars of charts. Set after init.")

(defvar sw-font-size (if sw-is-mac 13 11.5)
  "Default font size in points (may be fractional, e.g. 10.5).")

;; Family and size come from the dotfiles theme (`make theme` there), which
;; sets the macOS size 4/3 of the Linux one, as macOS points are larger
(load (expand-file-name "~/.config/theme/font.el") t t)

;; Set the font as a frame parameter so the first frame is created with
;; it, no face exists to touch this early
(push `(font . ,(format "%s-%s" sw-font-family sw-font-size))
      default-frame-alist)

;; Prevent font cache compaction for better performance
(setq inhibit-compacting-font-caches t)

;; Prevent flickering during resize
(setq frame-inhibit-implied-resize t)

;; Faster file-name-handler during startup
(defvar sw-file-name-handler-alist file-name-handler-alist)
;; Back before the files of the command line are opened: compressed ones need
;; the handlers, and without them `recentf-mode' takes remote files for
;; missing ones and forgets them
(setq file-name-handler-alist nil)
(add-hook 'after-init-hook
          (lambda ()
            (setq file-name-handler-alist sw-file-name-handler-alist)))

;; Native compilation settings
(setq native-comp-async-report-warnings-errors 'silent)

;; Prefer newer .el files over older .elc
(setq load-prefer-newer t)

;; Disable bidirectional text scanning for performance
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; Faster rendering
(setq-default truncate-lines t)
(setq truncate-partial-width-windows nil
      fast-but-imprecise-scrolling t
      redisplay-skip-fontification-on-input t)

;;; early-init.el ends here
