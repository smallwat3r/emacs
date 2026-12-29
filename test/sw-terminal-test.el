;;; sw-terminal-test.el --- Tests of sw-terminal -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  The SSH config files are temporary ones.

;;; Code:

(require 'ert)
(require 'sw-test-helpers)
(require 'sw-terminal)

(ert-deftest sw-terminal-test-ssh-config-hosts ()
  (sw-test-with-temp-dir
    (with-temp-file "config"
      (insert "Host alpha beta\n"
              "  HostName 192.0.2.1\n"
              "Host *.example.com !skip gamma?\n"
              "host lower.case\n"
              "Match host matched\n"
              "  Host indented\n"))
    (with-temp-file "work"
      (insert "Host alpha\tdelta_1\n"))
    (let ((sw-ssh-config-files (list (expand-file-name "config")
                                     (expand-file-name "work")
                                     (expand-file-name "missing"))))
      ;; Patterns, a Match block and indented lines are no aliases,
      ;; a host in two files comes once, a missing file is skipped
      (should (equal (sort (sw-ssh-config-hosts) #'string<)
                     '("alpha" "beta" "delta_1" "lower.case"))))))

(ert-deftest sw-terminal-test-tmux-mouse ()
  (let (type calls)
    (cl-letf (((symbol-function 'tty-type) (lambda (&rest _) type))
              ((symbol-function 'xterm-mouse-mode)
               (lambda (arg) (push arg calls))))
      ;; A graphical frame has no type
      (dolist (other '(nil "xterm-256color" "foot"))
        (setq type other)
        (sw-terminal-tmux-mouse))
      (should-not calls)
      (setq type "tmux-256color")
      (sw-terminal-tmux-mouse)
      (should (equal calls '(1))))))

(ert-deftest sw-terminal-test-cursor-shape ()
  (let ((type "tmux-256color") graphic sent)
    (cl-letf (((symbol-function 'tty-type) (lambda (&rest _) type))
              ((symbol-function 'display-graphic-p) (lambda (&rest _) graphic))
              ((symbol-function 'send-string-to-terminal)
               (lambda (string &rest _) (push string sent))))
      (unwind-protect
          (with-temp-buffer
            (setq-local cursor-type '(bar . 2))
            (sw-terminal-update-cursor-shape)
            (should (equal (nreverse sent) '("\e[6 q" "\e]2;Emacs 6\a")))
            ;; Nothing goes out for the same shape, nor to a graphical frame
            (setq sent nil)
            (sw-terminal-update-cursor-shape)
            (setq-local cursor-type 'box)
            (setq graphic t)
            (sw-terminal-update-cursor-shape)
            (should-not sent)
            ;; The title is only for tmux
            (setq graphic nil
                  type "foot")
            (sw-terminal-update-cursor-shape)
            (should (equal sent '("\e[2 q"))))
        (set-terminal-parameter nil 'sw-cursor-shape nil)))))

(provide 'sw-terminal-test)
;;; sw-terminal-test.el ends here
