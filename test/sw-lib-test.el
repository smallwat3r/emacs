;;; sw-lib-test.el --- Tests of sw-lib -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'sw-lib)

(ert-deftest sw-lib-test-completion-table-keeps-order ()
  (let ((table (sw-completion-table-in-order '("zeta" "alpha" "mid"))))
    (should (equal (all-completions "" table) '("zeta" "alpha" "mid")))
    (should (equal (all-completions "a" table) '("alpha")))
    (let ((metadata (completion-metadata "" table nil)))
      (should (eq (completion-metadata-get metadata 'display-sort-function)
                  #'identity))
      (should (eq (completion-metadata-get metadata 'cycle-sort-function)
                  #'identity)))))

(ert-deftest sw-lib-test-completion-table-takes-an-alist ()
  (let ((table (sw-completion-table-in-order '(("beta" . 1) ("alpha" . 2)))))
    (should (equal (all-completions "" table) '("beta" "alpha")))
    (should (test-completion "alpha" table))
    (should-not (test-completion "gamma" table))))

(ert-deftest sw-lib-test-common-indent ()
  (should (equal (sw-string-common-indent "    a\n      b\n\n    c") "    "))
  ;; Blank lines, even shorter ones of spaces, do not count
  (should (equal (sw-string-common-indent "    a\n  \n    b") "    "))
  (should (equal (sw-string-common-indent "\ta\n\t\tb") "\t"))
  (should (equal (sw-string-common-indent "\t  a\n\t b") "\t "))
  (should (equal (sw-string-common-indent "\ta\n    b") ""))
  (should (equal (sw-string-common-indent "a\n  b") ""))
  (should (equal (sw-string-common-indent "  \n\n") ""))
  (should (equal (sw-string-common-indent "") "")))

(ert-deftest sw-lib-test-reindent ()
  (let ((code "\tif x:\n\t\ty()\n\n\t  \n\tz()"))
    (should (equal (sw-string-reindent code "\t" "")
                   "if x:\n\ty()\n\n\t  \nz()"))
    ;; Back where it was, blank lines as they were
    (should (equal (sw-string-reindent (sw-string-reindent code "\t" "") "" "\t")
                   code)))
  (should (equal (sw-string-reindent "a\n b" "" "  ") "  a\n   b")))

;;; Running a command

(defun sw-lib-test--said-of-running (command &optional during)
  "Run COMMAND with `sw-run-async', return the last it said.
DURING is called with its process before it ends."
  (let (said)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args)
                 (setq said (apply #'format format args)))))
      (let* ((process (sw-run-async command))
             (buffer (process-buffer process)))
        (when during
          (funcall during process))
        (with-timeout (5 (error "Still running"))
          (while (string-suffix-p "..." said)
            (accept-process-output process 0.05)))
        (should-not (buffer-live-p buffer))))
    said))

(ert-deftest sw-lib-test-run-async ()
  (should (equal (sw-lib-test--said-of-running '("true")) "true: done"))
  (should (equal (sw-lib-test--said-of-running '("sh" "-c" "echo no; exit 1"))
                 "sh -c echo no; exit 1 failed: no")))

(ert-deftest sw-lib-test-run-async-with-its-buffer-killed ()
  (should (equal (sw-lib-test--said-of-running
                  '("sleep" "10")
                  (lambda (process)
                    (let ((kill-buffer-query-functions nil))
                      (kill-buffer (process-buffer process)))))
                 "sleep 10 failed: its buffer was killed")))

(provide 'sw-lib-test)
;;; sw-lib-test.el ends here
