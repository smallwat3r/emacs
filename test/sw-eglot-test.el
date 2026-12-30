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
(defvar sw-eglot-trusted-directories)
(defvar sw-eglot--refused)
(declare-function sw-eglot-ensure "sw-eglot" ())
(declare-function sw-eglot-trust "sw-eglot" ())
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

;;; Trusted projects

(defun sw-eglot-test--open (file answer)
  "Open FILE as the hook of a mode does, with a command run after.
Return what happened: `asked', to which the answer is ANSWER, `started'
and `saved', in order."
  (let (happened)
    (cl-letf (((symbol-function 'eglot-ensure)
               (lambda () (push 'started happened)))
              ((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (push 'asked happened) answer))
              ((symbol-function 'customize-save-variable)
               (lambda (variable value &rest _)
                 (push 'saved happened)
                 (set variable value))))
      (with-temp-buffer
        (setq buffer-file-name file
              default-directory (file-name-directory file))
        (let ((inhibit-message t))
          (sw-eglot-ensure)
          (run-hooks 'post-command-hook)
          (run-hooks 'post-command-hook))
        (setq buffer-file-name nil)))
    (nreverse happened)))

(ert-deftest sw-eglot-test-asks-once-to-trust-a-project ()
  (sw-test-with-temp-dir
    (let ((one (expand-file-name "one/a.py"))
          (below (expand-file-name "one/sub/b.py"))
          (two (expand-file-name "two/a.py"))
          (sw-eglot-trusted-directories nil)
          (sw-eglot--refused nil))
      (dolist (dir '("one/.git" "one/sub" "two/.git"))
        (make-directory dir t))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _)
                   (cons 'transient
                         (locate-dominating-file default-directory ".git")))))
        ;; Refused, not asked again
        (should (equal (sw-eglot-test--open one nil) '(asked)))
        (should (equal (sw-eglot-test--open below t) nil))
        ;; Another project is asked about, then trusted
        (should (equal (sw-eglot-test--open two t) '(asked saved started)))
        (should (equal (sw-eglot-test--open two nil) '(started)))
        ;; Not the one next to it
        (should (equal (sw-eglot-test--open one nil) nil))
        ;; All that is below a trusted directory is
        (let ((sw-eglot-trusted-directories (list default-directory)))
          (should (equal (sw-eglot-test--open below nil) '(started))))))))

(ert-deftest sw-eglot-test-starts-in-local-files-alone ()
  (let ((sw-eglot-trusted-directories '("/"))
        (sw-eglot--refused nil))
    (should-not (sw-eglot-test--open "/ssh:host:/project/a.py" t))
    ;; As the buffers that fontify the code of a document
    (with-temp-buffer
      (cl-letf (((symbol-function 'eglot-ensure)
                 (lambda () (ert-fail "Started"))))
        (sw-eglot-ensure)))))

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
