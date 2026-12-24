;;; sw-early-init-test.el --- Tests of early-init.el -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  What early-init.el changes for the startup
;; alone, and gives back at a later point of it, is bound around its
;; loading: a batch Emacs never gets to that point.

;;; Code:

(require 'ert)

(defvar sw-first-file-hook)
(declare-function sw--run-first-file "early-init" (&rest _))

(let ((file-name-handler-alist file-name-handler-alist)
      (gc-cons-threshold gc-cons-threshold)
      (gc-cons-percentage gc-cons-percentage))
  (load (expand-file-name "../early-init.el"
                          (file-name-directory (or load-file-name
                                                   buffer-file-name)))
        nil t))

(ert-deftest sw-early-init-test-first-hook-goes-on-past-an-error ()
  (let* ((ran nil)
         (sw-first-file-hook (list (lambda () (push 'first ran))
                                   (lambda () (error "Failed"))
                                   (lambda () (push 'last ran))))
         (debug-on-error nil)
         (inhibit-message t))
    (sw--run-first-file)
    (should (equal ran '(last first)))
    ;; Once only
    (sw--run-first-file)
    (should (equal ran '(last first)))))

(provide 'sw-early-init-test)
;;; sw-early-init-test.el ends here
