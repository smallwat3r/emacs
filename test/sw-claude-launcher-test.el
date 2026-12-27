;;; sw-claude-launcher-test.el --- Tests of sw-claude-launcher -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'cl-lib)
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

;;; The image and the egress filter

(ert-deftest sw-claude-launcher-test-pins-are-those-of-the-checkout ()
  (let ((sw-claude-airlock-script "/clone/bin/claude-airlock")
        (sw-claude-airlock-checkout "/checkout")
        ran)
    (cl-letf (((symbol-function 'compile)
               (lambda (command &rest _) (setq ran command))))
      (sw-claude-upgrade-sandbox))
    (should (equal ran "/checkout/docker/update-pins.py"))))

(provide 'sw-claude-launcher-test)
;;; sw-claude-launcher-test.el ends here
