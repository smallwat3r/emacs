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
(defvar eglot-stay-out-of)
(defvar flymake-diagnostic-functions)
(defvar sw-eglot-servers)
(defvar sw-eglot--servers-warned)
(declare-function flymake-diagnostics "flymake" (&optional beg end))
(declare-function flymake-make-diagnostic "flymake"
                  (locus beg end type text &optional data overlay-properties))
(declare-function flymake-mode "flymake" (&optional arg))
(declare-function flymake-start "flymake" (&optional deferred force))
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

;;; Diagnostics

(defun sw-eglot-test--report (report &rest _)
  "Report an error to Flymake with REPORT, on code the server says is unused."
  (funcall report
           (list (flymake-make-diagnostic
                  (current-buffer) (point-min) (point-max)
                  'eglot-error "unused" nil
                  '((face . eglot-diagnostic-tag-unnecessary-face))))))

(ert-deftest sw-eglot-test-diagnostics-are-there-but-not-shown ()
  (require 'eglot)
  (should-not (memq 'flymake eglot-stay-out-of))
  ;; Under the name of the backend of Eglot, a fixed Flymake runs no other in
  ;; a buffer that is not trusted, as this one
  (cl-letf (((symbol-function 'eglot-flymake-backend) #'sw-eglot-test--report))
    (with-temp-buffer
      (insert "text")
      (setq-local flymake-diagnostic-functions '(eglot-flymake-backend))
      (flymake-mode)
      (run-hooks 'eglot-managed-mode-hook)
      (flymake-start)
      ;; Those Eglot sends with a request for code actions
      (should (length= (flymake-diagnostics) 1))
      (let ((overlays (overlays-in (point-min) (point-max))))
        (should overlays)
        (dolist (overlay overlays)
          (should-not (overlay-get overlay 'face))
          (should-not (overlay-get overlay 'before-string))))
      (should-not (memq 'flymake-eldoc-function
                        eldoc-documentation-functions)))))

(provide 'sw-eglot-test)
;;; sw-eglot-test.el ends here
