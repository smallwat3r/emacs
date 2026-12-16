;;; sw-claude-tmux-test.el --- Tests of sw-claude-tmux -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-test-helpers)
(require 'sw-claude-tmux)

;;; A session over in its window

(ert-deftest sw-claude-tmux-test-held-report ()
  (should (equal (sw-claude--held-report
                  (concat "output\nclaude-airlock: review a.txt\n"
                          "claude-airlock: done, Enter closes this window  \n\n"))
                 "claude-airlock: review a.txt"))
  (should-not (sw-claude--held-report
               (concat "output\nclaude-airlock: done with status 1,"
                       " Enter closes this window\n"))))

;;; Talking to tmux

(ert-deftest sw-claude-tmux-test-tmux-socket-in ()
  (sw-test-with-temp-dir
    (let ((process-environment (cons (concat "XDG_STATE_HOME="
                                             default-directory)
                                     process-environment)))
      (make-directory (sw-claude--tmux-dir) t)
      (let ((socket (expand-file-name "proj-default" (sw-claude--tmux-dir))))
        (should (equal (sw-claude--tmux-socket-in
                        (format "tmux -u -S %s -f /dev/null attach" socket))
                       socket))
        (should-not (sw-claude--tmux-socket-in
                     "tmux -S /elsewhere/proj-default attach"))
        (should-not (sw-claude--tmux-socket-in nil))))))

(provide 'sw-claude-tmux-test)
;;; sw-claude-tmux-test.el ends here
