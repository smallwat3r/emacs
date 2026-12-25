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

(ert-deftest sw-theme-test-dark-terminal-keeps-the-faces-of-the-theme ()
  (unwind-protect
      (progn
        ;; The black background Termux reports, nil for no faces to recompute
        (should-not (xterm-maybe-set-dark-background-mode 0 0 0))
        (should-not (terminal-parameter nil 'background-mode)))
    (set-terminal-parameter nil 'background-mode nil)))

(provide 'sw-theme-test)
;;; sw-theme-test.el ends here
