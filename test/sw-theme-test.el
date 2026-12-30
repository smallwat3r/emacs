;;; sw-theme-test.el --- Tests of sw-theme.el -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-test-helpers)
(require 'term/xterm)

;; Defined in early-init.el
(defvar sw-font-family "Monospace")
(defvar sw-config-directory
  (expand-file-name "../" (file-name-directory (or load-file-name
                                                   buffer-file-name))))

(sw-test-require 'sw-theme)

(defvar sw-terminal-palette)
(declare-function sw-terminal-palette-faces "sw-theme" (name-function attributes))

(defun sw-theme-test--report-background (red green blue)
  "Have the terminal report RED, GREEN and BLUE as its background.
Calls the function of term/xterm.el for it, that Emacs 31 renamed."
  (funcall (if (fboundp 'xterm--set-background-mode)
               'xterm--set-background-mode
             'xterm-maybe-set-dark-background-mode)
           red green blue))

(ert-deftest sw-theme-test-dark-terminal-keeps-the-faces-of-the-theme ()
  (unwind-protect
      (progn
        ;; The black background Termux reports, nil for no faces to recompute
        (should-not (sw-theme-test--report-background 0 0 0))
        (should-not (terminal-parameter nil 'background-mode)))
    (set-terminal-parameter nil 'background-mode nil)))

(defconst sw-theme-test--themes
  (expand-file-name "../themes/"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The directory of the themes of the config.")

(ert-deftest sw-theme-test-one-theme-at-a-time ()
  (let ((custom-theme-directory sw-theme-test--themes))
    (unwind-protect
        (progn
          (load-theme 'wombat t)
          (load-theme 'creamy-dark t)
          (should (equal custom-enabled-themes '(creamy-dark)))
          (should (eq (frame-parameter nil 'background-mode) 'dark))
          (load-theme 'wombat t)
          (should (equal custom-enabled-themes '(wombat))))
      (mapc #'disable-theme custom-enabled-themes))))

(ert-deftest sw-theme-test-no-italics-in-a-terminal ()
  (let ((custom-theme-directory sw-theme-test--themes))
    (unwind-protect
        (progn
          (load-theme 'creamy-dark t)
          (dolist (face '(font-lock-doc-face
                          font-lock-comment-face
                          completions-annotations))
            (should (eq (face-attribute face :slant nil t) 'normal))
            ;; The rest of the theme stays
            (should (face-foreground face))))
      (mapc #'disable-theme custom-enabled-themes))))

(ert-deftest sw-theme-test-terminal-palette-is-for-a-light-background ()
  (let ((mode (frame-parameter nil 'background-mode))
        (face 'sw-theme-test-palette-0))
    (unwind-protect
        (progn
          (sw-terminal-palette-faces
           (lambda (index) (format "sw-theme-test-palette-%d" index))
           '(:foreground))
          (set-frame-parameter nil 'background-mode 'light)
          (face-spec-recalc face nil)
          (should (equal (face-foreground face) (aref sw-terminal-palette 0)))
          (set-frame-parameter nil 'background-mode 'dark)
          (face-spec-recalc face nil)
          (should-not (face-foreground face)))
      (set-frame-parameter nil 'background-mode mode))))

(provide 'sw-theme-test)
;;; sw-theme-test.el ends here
