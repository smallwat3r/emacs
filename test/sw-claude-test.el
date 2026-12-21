;;; sw-claude-test.el --- Tests of sw-claude -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  Nothing here starts a session or the launcher.
;; The commands are checked in a fresh Emacs, which loads what init.el
;; loads of the Claude modules and nothing else: here the other tests
;; have loaded modules already, and would hide one that init.el misses.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'pcase)

(declare-function sw-claude--read-options "sw-claude" (&optional exclude))

(defconst sw-claude-test--file (or load-file-name buffer-file-name)
  "This file, for the fresh Emacs to load.")

(defun sw-claude-test--lisp-dir ()
  "Return the directory of the modules, lisp/."
  (file-name-directory (locate-library "sw-claude-core")))

(defun sw-claude-test--matches (file regexp &optional group)
  "Return the symbols of the matches of REGEXP in FILE, GROUP of each.
FILE is relative to lisp/, without duplicates."
  (let (names)
    (with-temp-buffer
      (insert-file-contents (expand-file-name file (sw-claude-test--lisp-dir)))
      (while (re-search-forward regexp nil t)
        (push (intern (match-string (or group 0))) names)))
    (delete-dups (nreverse names))))

(defun sw-claude-test--layout-commands (node)
  "Return the commands of NODE, a transient layout or part of one.
Its vectors and lists are walked whatever their shape, which changes
between versions of transient, for the value of each :command."
  (cond ((vectorp node)
         (mapcan #'sw-claude-test--layout-commands (append node nil)))
        ((consp node)
         (let (commands)
           (while (consp node)
             (if (and (eq (car node) :command) (consp (cdr node)))
                 (progn (push (cadr node) commands)
                        (setq node (cddr node)))
               (setq commands (nconc (sw-claude-test--layout-commands
                                      (car node))
                                     commands)
                     node (cdr node))))
           commands))))

(defun sw-claude-test--menu-commands (menu)
  "Return the sw-claude commands the transient MENU offers."
  (seq-filter (lambda (command)
                (and (symbolp command)
                     (string-prefix-p "sw-claude" (symbol-name command))))
              (sw-claude-test--layout-commands
               (get menu 'transient--layout))))

(defun sw-claude-test--commands-as-init ()
  "Load the Claude modules init.el loads, return what names commands.
A list of the modules, the sw-claude symbols of the keybindings, the
commands of the menus, and those of either that are not defined."
  (let ((features (sw-claude-test--matches
                   "../init.el" "^(require '\\(sw-claude[-a-z]*\\))" 1)))
    (mapc #'require features)
    (let ((bound (sw-claude-test--matches "sw-keybindings.el"
                                          "\\_<sw-claude[-a-z]*\\_>"))
          (menus (append
                  (sw-claude-test--menu-commands 'sw-claude-airlock-menu)
                  (sw-claude-test--menu-commands 'sw-claude-trace-menu))))
      (list features bound menus
            (seq-remove #'commandp (append bound menus))))))

(defun sw-claude-test--in-fresh-emacs (form)
  "Return the value of FORM in a fresh Emacs with lisp/ and this file only."
  (with-temp-buffer
    (should (zerop (call-process
                    (expand-file-name invocation-name invocation-directory)
                    nil '(t nil) nil
                    "-Q" "--batch" "-L" (sw-claude-test--lisp-dir)
                    "-l" sw-claude-test--file
                    "--eval" (format "(prin1 %S)" form))))
    (goto-char (point-min))
    (read (current-buffer))))

(ert-deftest sw-claude-test-commands-are-defined ()
  (pcase-let ((`(,features ,bound ,menus ,undefined)
               (sw-claude-test--in-fresh-emacs
                '(sw-claude-test--commands-as-init))))
    (should (memq 'sw-claude features))
    ;; The keybindings and the layouts of the menus were read at all
    (should (memq 'sw-claude-commit bound))
    (should (memq 'sw-claude-with-options menus))
    (should (memq 'sw-claude-trace-follow menus))
    (should-not undefined)))

(defun sw-claude-test--read-options (inputs &optional exclude)
  "Return what `sw-claude--read-options' reads from INPUTS, and its prompts.
EXCLUDE as it takes it.  A list of the options, then of a (PROMPT .
CANDIDATES) for each time it asked."
  ;; Not at the top of the file, which the fresh Emacs loads too
  (require 'sw-claude)
  (let (asked)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt table &rest _)
                 (push (cons prompt (all-completions "" table)) asked)
                 (pop inputs))))
      (let ((options (sw-claude--read-options exclude)))
        (should-not inputs)
        (list options (nreverse asked))))))

(ert-deftest sw-claude-test-read-several-options ()
  (pcase-let ((`(,options ,asked)
               (sw-claude-test--read-options
                '("ssh-agent" "extra-dirs" "- start -"))))
    (should (equal options '("ssh-agent" "extra-dirs")))
    (should (equal (mapcar #'car asked)
                   '("Session options: "
                     "Session options (ssh-agent): "
                     "Session options (ssh-agent, extra-dirs): ")))
    ;; Starting comes first each time, and what is chosen is gone
    (pcase-dolist (`(,_ . ,candidates) asked)
      (should (equal (car candidates) "- start -")))
    (should (member "ssh-agent" (cdr (nth 0 asked))))
    (should-not (member "ssh-agent" (cdr (nth 1 asked))))
    (should (member "extra-dirs" (cdr (nth 1 asked))))
    (should-not (member "extra-dirs" (cdr (nth 2 asked))))))

(ert-deftest sw-claude-test-read-no-option ()
  (dolist (input '("" "- start -"))
    (should-not (car (sw-claude-test--read-options (list input))))))

(ert-deftest sw-claude-test-read-options-excluded ()
  (pcase-let ((`(,_ ,asked)
               (sw-claude-test--read-options '("model" "") '("worktree"))))
    (pcase-dolist (`(,_ . ,candidates) asked)
      (should-not (member "worktree" candidates)))))

(provide 'sw-claude-test)
;;; sw-claude-test.el ends here
