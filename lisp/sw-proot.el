;;; sw-proot.el --- Speed in PRoot, as in Termux on Android -*- lexical-binding: t -*-

;;; Commentary:
;; PRoot intercepts every system call, looking for a file takes it a fraction
;; of a millisecond.  A library is looked for in each directory of
;; `load-path', under each suffix, so most of the time Emacs takes to start
;; there goes to files that do not exist.  Here the directories are listed
;; once, and a daemon loads early what the first file would.

;;; Code:

;;; Finding libraries

;; No dynamic modules, nor compressed libraries: built-in ones are compiled
(setq load-suffixes '(".elc" ".el"))

;; Of each new terminal, two files are looked for in all of `load-path'
(setq term-file-prefix (expand-file-name "term/" lisp-directory))

(defvar sw-proot--listings (make-hash-table :test #'equal)
  "The libraries of each directory of `load-path', as a hash table of names.")

(defun sw-proot--listing (directory)
  "Return the names of the libraries of DIRECTORY, listed only once."
  (or (gethash directory sw-proot--listings)
      (let ((names (make-hash-table :test #'equal)))
        (dolist (file (ignore-errors
                        (directory-files directory nil "\\.elc?\\'" t)))
          (puthash (file-name-sans-extension file) t names))
        (puthash directory names sw-proot--listings))))

(defun sw-proot--locate (library)
  "Return the path of LIBRARY, without suffix, or nil to look for it as usual.
The listing can be out of date, the file it leads to is checked."
  (when-let* ((directory (seq-find (lambda (directory)
                                     (gethash library
                                              (sw-proot--listing directory)))
                                   load-path))
              (path (expand-file-name library directory))
              ((or (file-exists-p (concat path ".elc"))
                   (file-exists-p (concat path ".el")))))
    path))

(defun sw-proot--require (fn feature &optional filename &rest args)
  "Call FN, that is `require', with where FEATURE is when FILENAME is nil."
  (apply fn feature
         (or filename
             (unless (featurep feature)
               (sw-proot--locate (symbol-name feature))))
         args))

(advice-add 'require :around #'sw-proot--require)

;;; Version control

;; The others are looked for in the parents of each file opened
(setq vc-handled-backends '(Git))

;;; Clipboard

;; In tmux too, what is copied goes to Android through the terminal
(setq xterm-tmux-extra-capabilities '(modifyOtherKeys setSelection))

;;; Preload in a daemon

(defun sw-proot-preload ()
  "Load now what the first key and the first file would.
It takes seconds, which a daemon can spend before its first frame."
  (sw--run-first-input)
  (sw--run-first-file)
  (dolist (feature '(yasnippet consult embark magit))
    (condition-case err
        (require feature)
      (error (message "Preload of %s failed: %S" feature err)))))

(when (daemonp)
  (add-hook 'emacs-startup-hook #'sw-proot-preload 90))

(provide 'sw-proot)
;;; sw-proot.el ends here
