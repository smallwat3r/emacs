;;; sw-early-init-test.el --- Tests of early-init.el -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  What early-init.el changes for the startup
;; alone, and gives back at a later point of it, is bound around its
;; loading: a batch Emacs never gets to that point.

;;; Code:

(require 'ert)

(defvar sw-first-file-hook)
(defvar sw-config-directory)
(declare-function sw--run-first-file "early-init" (&rest _))

(defconst sw-early-init-test--root
  (expand-file-name "../" (file-name-directory (or load-file-name
                                                   buffer-file-name)))
  "The root of the config, the parent of test/.")

(defvar sw-early-init-test--written nil
  "Where early-init.el has Emacs write, the native code last.")

(let ((file-name-handler-alist file-name-handler-alist)
      (gc-cons-threshold gc-cons-threshold)
      (gc-cons-percentage gc-cons-percentage)
      (native-comp-eln-load-path (bound-and-true-p native-comp-eln-load-path))
      (user-emacs-directory sw-early-init-test--root)
      (auto-save-list-file-prefix auto-save-list-file-prefix)
      (abbrev-file-name abbrev-file-name)
      (package-user-dir package-user-dir)
      (package-quickstart-file package-quickstart-file)
      (process-environment (cons "XDG_DATA_HOME=/sw-test-data"
                                 process-environment)))
  (load (expand-file-name "early-init.el" sw-early-init-test--root) nil t)
  (setq sw-early-init-test--written
        (list user-emacs-directory auto-save-list-file-prefix
              abbrev-file-name package-user-dir package-quickstart-file
              (car native-comp-eln-load-path))))

(ert-deftest sw-early-init-test-emacs-writes-out-of-the-config ()
  (should (file-equal-p sw-config-directory sw-early-init-test--root))
  (should (equal (car sw-early-init-test--written) "/sw-test-data/emacs/"))
  (dolist (written (if (featurep 'native-compile)
                       sw-early-init-test--written
                     (butlast sw-early-init-test--written)))
    (should (string-prefix-p "/sw-test-data/emacs/" written))))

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
