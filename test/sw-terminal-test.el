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

(provide 'sw-terminal-test)
;;; sw-terminal-test.el ends here
