;;; sw-theme-test.el --- Tests of sw-theme.el -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-test-helpers)
(require 'term/xterm)

;; Defined in early-init.el
(defvar sw-font-family "Monospace")

(sw-test-require 'sw-theme)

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

(provide 'sw-theme-test)
;;; sw-theme-test.el ends here
