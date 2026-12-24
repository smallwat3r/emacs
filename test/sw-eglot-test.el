;;; sw-eglot-test.el --- Tests of sw-eglot -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  The module is loaded with its packages
;; deferred and nothing installed, as in sw-programming-test.el, and no
;; server is started.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'warnings)
(require 'sw-test-helpers)

(defvar use-package-always-defer)
(defvar use-package-ensure-function)
(defvar sw-eglot-servers)
(defvar sw-eglot--servers-warned)
(declare-function sw-eglot-warn-missing-server "sw-eglot" ())

(let ((use-package-always-defer t)
      (use-package-ensure-function #'ignore)
      ;; Its :ensure recipes, of elpaca, mean nothing to use-package alone
      (warning-suppress-log-types (cons '(use-package)
                                        warning-suppress-log-types)))
  (require 'sw-eglot))

(defun sw-eglot-test--warnings (mode &optional directory)
  "Return the warnings of two buffers of MODE, in DIRECTORY if given."
  (let ((sw-eglot-servers '(((sw-other-mode sw-test-mode) "sw-test-server" "--stdio")))
        (sw-eglot--servers-warned nil)
        warnings)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type message &rest _)
                 (push (cons type message) warnings))))
      (dotimes (_ 2)
        (with-temp-buffer
          (setq major-mode mode)
          (when directory
            (setq default-directory directory))
          (sw-eglot-warn-missing-server))))
    warnings))

(ert-deftest sw-eglot-test-warns-once-of-a-missing-server ()
  (should (equal (sw-eglot-test--warnings 'sw-test-mode)
                 '((sw-eglot . "LSP server sw-test-server not found in PATH")))))

(ert-deftest sw-eglot-test-does-not-warn ()
  ;; The server is there
  (sw-test-with-fake-program "sw-test-server" ""
    (should-not (sw-eglot-test--warnings 'sw-test-mode)))
  ;; The mode has none, or eglot does not start
  (should-not (sw-eglot-test--warnings 'text-mode))
  (should-not (sw-eglot-test--warnings 'sw-test-mode "/ssh:host:/")))

(provide 'sw-eglot-test)
;;; sw-eglot-test.el ends here
