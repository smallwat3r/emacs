;;; sw-claude-launcher-test.el --- Tests of sw-claude-launcher -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-claude-launcher)

;;; The launcher's output

(ert-deftest sw-claude-launcher-test-output-mode-copies-without-gutter ()
  (with-temp-buffer
    (sw-claude-output-mode)
    (let ((inhibit-read-only t))
      (insert "| reply\nclaude-airlock: done\n"))
    (should (equal (filter-buffer-substring (point-min) (point-max))
                   "reply\nclaude-airlock: done\n"))))

(provide 'sw-claude-launcher-test)
;;; sw-claude-launcher-test.el ends here
