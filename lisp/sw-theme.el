;;; sw-theme.el --- Theme configuration -*- lexical-binding: t -*-

;;; Commentary:
;; Theme and appearance settings.

;;; Code:

(require 'seq)

;;; Fonts (font variables defined in early-init.el)

;; No explicit :height on these faces so they inherit the default
;; face's height and `global-text-scale-adjust' scales them all.
(dolist (face '(fixed-pitch fixed-pitch-serif variable-pitch))
  (set-face-attribute face nil :family sw-font-family))

(defun sw-first-available-font (fonts families)
  "Return the first font from FONTS present in FAMILIES, or nil."
  (seq-find (lambda (font) (member font families)) fonts))

(defface sw-block-elements '((t))
  "Face block elements are drawn in, its family `sw-font-block'."
  :group 'faces)

(defun sw-setup-block-elements ()
  "Draw every block element, U+2580 to U+259F, in `sw-font-block'.
The primary font has few of them and draws its shade narrower than a
cell, the symbol fallback draws the rest wider.  A bar of full blocks
then shades, such as those of a chart, would be the longer the smaller
its value.  A fontset cannot help, a face's font wins for any glyph it
has, so the display table gives them a face of their own."
  (when sw-font-block
    (set-face-attribute 'sw-block-elements nil :family sw-font-block)
    (unless standard-display-table
      (setq standard-display-table (make-display-table)))
    (dotimes (offset 32)
      (let ((char (+ #x2580 offset)))
        (aset standard-display-table char
              (vector (make-glyph-code char 'sw-block-elements)))))))

;; Symbol and emoji fontsets
(defun sw-setup-fontsets ()
  "Configure fontsets for symbols and emoji, and the block elements font."
  ;; Resolve fonts from fallback lists now that display is available.
  ;; `font-family-list' is slow with many fonts installed, call it once.
  (let ((families (font-family-list)))
    (setq sw-font-symbol (sw-first-available-font sw-font-symbol-fallbacks families))
    (setq sw-font-emoji (sw-first-available-font sw-font-emoji-fallbacks families))
    (setq sw-font-block (sw-first-available-font sw-font-block-fallbacks families)))
  (when sw-font-symbol
    (set-fontset-font t 'symbol sw-font-symbol nil 'prepend)
    (set-fontset-font t 'mathematical sw-font-symbol nil 'prepend))
  (when sw-font-emoji
    (set-fontset-font t 'emoji sw-font-emoji nil 'prepend))
  (sw-setup-block-elements))

(defun sw-setup-fontsets-once ()
  "Run `sw-setup-fontsets' on the first graphical frame, then remove hook.
Only acts on a graphical frame so a daemon whose first frame is a
TTY still configures fonts when a GUI frame is created later."
  (when (display-graphic-p)
    (sw-setup-fontsets)
    (remove-hook 'server-after-make-frame-hook #'sw-setup-fontsets-once)))

;; Symbol and emoji fallbacks are not needed for the first paint, keep
;; the font enumeration off the startup path
(if (daemonp)
    (add-hook 'server-after-make-frame-hook #'sw-setup-fontsets-once)
  (run-with-idle-timer 1 nil #'sw-setup-fontsets))

(setq-default line-spacing 0)

;;; Frame appearance
(setq-default left-fringe-width 0
              right-fringe-width 0)

;; Window dividers
(setq window-divider-default-places t
      window-divider-default-bottom-width 1
      window-divider-default-right-width 1)
(window-divider-mode 1)

;; A terminal has no dividers, it draws a `|' on each line, with gaps between
;; them.  This one joins up, as the line of the mode line does
(unless standard-display-table
  (setq standard-display-table (make-display-table)))
(set-display-table-slot standard-display-table 'vertical-border ?│)

;; A terminal tells Emacs its background, and a dark one, as that of Termux,
;; turns on the faces made for a dark background: Magit and diffs would have
;; them on the light background of the theme.  Without it Emacs goes by the
;; background of the theme, as in a graphical frame.  Emacs 31 renamed the
;; function.
(static-if (< emacs-major-version 31)
    (advice-add 'xterm-maybe-set-dark-background-mode :override #'ignore)
  (advice-add 'xterm--set-background-mode :override #'ignore))

;; Themes

;; Those of this config, such as creamy-dark
(setq custom-theme-directory (expand-file-name "themes/" sw-config-directory))

(defun sw-theme-disable-others (theme)
  "Disable every theme but THEME, which was just enabled.
Emacs stacks them: the faces THEME leaves alone would keep the colours
of the theme before it."
  ;; Enabling a theme enables that of the user again, which stays
  (unless (eq theme 'user)
    (mapc #'disable-theme (remq theme custom-enabled-themes))))

(add-hook 'enable-theme-functions #'sw-theme-disable-others)

(use-package creamy-theme
  :ensure (:wait t)
  :demand t
  :config
  (load-theme 'creamy t))

;; The themes have these in italics.  The font has none, so a graphical frame
;; draws them upright, but a terminal such as Termux slants the font itself.
;; This spec comes after those of a theme.
(dolist (face '(font-lock-doc-face
                font-lock-comment-face
                completions-annotations))
  (face-spec-set face '((((type tty)) :slant normal))))

;;; Terminal colours

(defconst sw-terminal-palette
  ["#000000" "#aa0000" "#00aa00" "#aa5500"
   "#0000aa" "#aa00aa" "#00aaaa" "#555555"
   "#444444" "#cc0000" "#00cc00" "#cc7700"
   "#0000cc" "#cc00cc" "#00cccc" "#333333"]
  "The 16 ANSI colours, picked to read well on a light background.
In the order of the escape codes: black, red, green, yellow, blue,
magenta, cyan and white, then their bright variants.")

(defun sw-terminal-palette-faces (name-function attributes)
  "Give each colour of `sw-terminal-palette' to a face, on a light background.
A dark one keeps the colours of its theme.  NAME-FUNCTION returns the
name of the face of the colour at an index of the palette, ATTRIBUTES
lists the attributes of the face to set to the colour, such as
:foreground."
  (seq-do-indexed
   (lambda (colour index)
     (face-spec-set
      (intern (funcall name-function index))
      `((((background light))
         ,@(mapcan (lambda (attribute) (list attribute colour)) attributes)))))
   sw-terminal-palette))

(defun sw-terminal--ansi-color-face (index)
  "Return the name of the ansi-color face of the colour at INDEX."
  (format "ansi-color-%s%s"
          (if (< index 8) "" "bright-")
          (aref ["black" "red" "green" "yellow" "blue" "magenta" "cyan" "white"]
                (mod index 8))))

;; The stock faces are made for a dark background, their yellow, green
;; and cyan wash out on a light one.  They colour every buffer that
;; goes through ansi-color: compilation, Magit processes, the output
;; of the Claude sandbox launcher.
(with-eval-after-load 'ansi-color
  (sw-terminal-palette-faces #'sw-terminal--ansi-color-face
                             '(:foreground :background)))

(with-eval-after-load 'eat
  (sw-terminal-palette-faces (lambda (index) (format "eat-term-color-%d" index))
                             '(:foreground)))

;; Highlight TODO/FIXME keywords
(defface sw-todo
  '((default :inherit hl-todo)
    (((background dark)) :foreground "#ff5340")
    (t :foreground "#cc0000"))
  "Face of the TODO keyword, whose red has to stand out on any background."
  :group 'faces)

(use-package hl-todo
  :hook (prog-mode . hl-todo-mode)
  :custom
  (hl-todo-keyword-faces
   '(("TODO"       . sw-todo)
     ("FIXME"      . "#ff6c6b")
     ("HACK"       . "#b8860b")
     ("NOTE"       . "#4682b4")
     ("DEPRECATED" . "#2e8b57"))))

;; Rainbow delimiters for better paren visibility
(use-package rainbow-delimiters
  :hook ((emacs-lisp-mode lisp-mode) . rainbow-delimiters-mode))

;; Warm colors for nighttime coding
(use-package warm-mode
  :ensure (:host github :repo "smallwat3r/emacs-warm-mode")
  :custom
  (warm-mode-warmth 0.25)
  (warm-mode-dim 0.9))

(provide 'sw-theme)
;;; sw-theme.el ends here
