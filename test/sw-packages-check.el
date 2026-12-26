;;; sw-packages-check.el --- Check what the config uses of its packages -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make check', in the whole config with its packages
;; installed.  The config calls and sets a few things that packages keep
;; to themselves, and advises some of their functions.  An update that
;; renames one is not an error: the advice of a function that does not
;; exist never runs, a variable that does not exist is set to no effect.
;; What lisp/ declares for the compiler, with `declare-function' or a
;; `defvar' without a value, is the list of what it uses, so each of
;; these has to be defined once its package is loaded, as does each
;; function it advises.

;;; Code:

(require 'pcase)
(require 'seq)

(defconst sw-packages-check--directory
  (expand-file-name "../lisp" (file-name-directory
                               (or load-file-name buffer-file-name)))
  "The directory of the modules.")

(defun sw-packages-check--forms (file)
  "Return the top-level forms of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let (forms)
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defun sw-packages-check--function-problem (function library)
  "Return what is wrong with FUNCTION, declared to be of LIBRARY, or nil."
  (condition-case err
      (progn
        (require (intern library))
        (unless (fboundp function)
          (format "%s is not a function of %s" function library)))
    (error (format "%s: %s" function (error-message-string err)))))

(defun sw-packages-check--advised (form)
  "Return the functions that `advice-add' is called for in FORM.
Of a `static-if' only the branch for this Emacs counts, the other may
advise a function that another version has."
  (pcase form
    (`(static-if . ,_) (sw-packages-check--advised (macroexpand-1 form)))
    (`(advice-add ',function . ,_) (list function))
    ((pred consp)
     (let (advised)
       (while (consp form)
         (setq advised (append advised (sw-packages-check--advised (pop form)))))
       advised))))

(defun sw-packages-check--advice-problem (function)
  "Return what is wrong with the advice of FUNCTION, or nil.
Loads the package FUNCTION is autoloaded from: an advice waits for a
function that is not defined yet."
  (condition-case err
      (let ((definition (symbol-function function)))
        (when (autoloadp definition)
          (autoload-do-load definition function))
        (unless (fboundp function)
          (format "%s has an advice and is not a function" function)))
    (error (format "%s: %s" function (error-message-string err)))))

(defun sw-packages-check--file-problems (file)
  "Return what is wrong with what FILE declares and advises.
The functions it declares go first, they load the packages of the rest."
  (let ((forms (sw-packages-check--forms file)))
    (mapcar
     (lambda (problem)
       (format "%s: %s" (file-name-nondirectory file) problem))
     (append
      (seq-keep (lambda (form)
                  (pcase form
                    (`(declare-function ,function ,library . ,_)
                     (sw-packages-check--function-problem function library))))
                forms)
      (seq-keep (lambda (form)
                  (pcase form
                    ((and `(defvar ,variable) (guard (not (boundp variable))))
                     (format "%s is not a variable" variable))))
                forms)
      (seq-keep #'sw-packages-check--advice-problem
                (sw-packages-check--advised forms))))))

(defun sw-packages-check-batch ()
  "Check what the modules use of the packages, and report.
Exits with 1 if some of it does not exist."
  (let* ((files (directory-files sw-packages-check--directory t
                                 "\\`[^.].*\\.el\\'"))
         (problems (mapcan #'sw-packages-check--file-problems files)))
    (dolist (problem problems)
      (message "%s" problem))
    (message "%d problem(s) with what %d modules use of the packages"
             (length problems) (length files))
    (when (or problems (null files))
      (kill-emacs 1))))

(provide 'sw-packages-check)
;;; sw-packages-check.el ends here
