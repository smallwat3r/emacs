;;; sw-lib-test.el --- Tests of sw-lib -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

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

(provide 'sw-lib-test)
;;; sw-lib-test.el ends here
