;;; sw-bindings-check.el --- Check that the leader keys run commands -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make check', in the whole config with its packages
;; installed.  Each key behind SPC, and behind SPC m in the modes with
;; keys of their own there, has to run a command.  The package of the
;; command is loaded to tell: an autoload is no proof of it, as
;; use-package makes one of any name that :commands lists.  A command
;; that an update of its package renames or removes would otherwise be
;; missed only once its key is pressed.

;;; Code:

(require 'pcase)
(require 'seq)

(defvar sw-leader-map)
(defvar sw-local-leader-alist)

(defconst sw-bindings-check--features
  '(;; The modes with keys behind SPC m, defined once they are loaded
    python sql go-ts-mode)
  "What to load before looking at the keys.")

(defun sw-bindings-check--bindings (keymap prefix)
  "Return the bindings of KEYMAP, as (KEYS . DEFINITION), KEYS after PREFIX.
Those of the keymaps in it are among them, in place of these."
  (let (bindings)
    (map-keymap
     (lambda (event _)
       ;; Looked up, for the definition without its which-key label
       (let ((definition (lookup-key keymap (vector event)))
             (keys (concat prefix " " (key-description (vector event)))))
         (cond ((keymapp definition)
                (setq bindings (nconc (sw-bindings-check--bindings
                                       definition keys)
                                      bindings)))
               (definition
                (push (cons keys definition) bindings)))))
     keymap)
    bindings))

(defun sw-bindings-check--problem (definition)
  "Return what is wrong with DEFINITION, that of a key, nil if it is a command.
Loads the package it is autoloaded from."
  (condition-case err
      (let ((function (indirect-function definition)))
        (when (autoloadp function)
          (autoload-do-load function definition))
        (unless (commandp definition)
          "is not a command"))
    (error (error-message-string err))))

(defun sw-bindings-check-batch ()
  "Check the keys behind SPC and SPC m, and report.
Exits with 1 if one of them runs no command."
  (mapc #'require sw-bindings-check--features)
  (let* ((bindings
          (append (sw-bindings-check--bindings sw-leader-map "SPC")
                  (mapcan (pcase-lambda (`(,mode . ,keymap))
                            (sw-bindings-check--bindings
                             keymap (format "%s: SPC m" mode)))
                          (copy-sequence sw-local-leader-alist))))
         (problems (seq-keep (pcase-lambda (`(,keys . ,definition))
                               (when-let* ((problem (sw-bindings-check--problem
                                                     definition)))
                                 (format "%s runs %s: %s"
                                         keys definition problem)))
                             bindings)))
    (dolist (problem (sort problems #'string<))
      (message "%s" problem))
    (message "%d of %d leader keys failed" (length problems) (length bindings))
    (when (or problems (null bindings))
      (kill-emacs 1))))

(provide 'sw-bindings-check)
;;; sw-bindings-check.el ends here
