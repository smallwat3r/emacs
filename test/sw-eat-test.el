;;; sw-eat-test.el --- Tests of sw-eat -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  Nothing here starts a terminal.  The shell
;; code sent to a remote shell over TRAMP runs in each POSIX shell
;; there is here, dash, the /bin/sh of Debian and of many containers,
;; among them.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'sw-test-helpers)
(require 'sw-eat)

(defvar eat-terminal)

;;; Sending to the terminal

(ert-deftest sw-eat-test-yank-is-a-paste ()
  (let (typed pasted)
    (cl-letf (((symbol-function 'sw-eat--follow-cursor) #'ignore)
              ((symbol-function 'eat-term-send-string)
               (lambda (_terminal string) (push string typed)))
              ((symbol-function 'eat-term-send-string-as-yank)
               (lambda (_terminal args) (push (string-join args) pasted))))
      (let ((kill-ring nil)
            (interprogram-paste-function nil)
            (interprogram-cut-function nil))
        (with-temp-buffer
          (let ((eat-terminal 'terminal))
            (kill-new "one\ntwo\n")
            (sw-eat-yank)
            ;; What ends a paste, and would have the rest typed
            (kill-new "one\e[201~\ntwo\n")
            (sw-eat-yank)))))
    (should-not typed)
    (should (equal (nreverse pasted) '("one\ntwo\n" "one[201~\ntwo\n")))))

;;; zsh history

(defmacro sw-eat-test--with-history (lines &rest body)
  "Run BODY with HISTFILE a temporary file of LINES."
  (declare (indent 1) (debug t))
  `(sw-test-with-temp-dir
     (with-temp-file "history"
       (insert (string-join ,lines "\n") "\n"))
     (let ((process-environment
            (cons (concat "HISTFILE=" (expand-file-name "history"))
                  process-environment)))
       ,@body)))

(ert-deftest sw-eat-test-zsh-history-candidates ()
  (sw-eat-test--with-history '(": 1700000000:0;ls"
                               ": 1700000001:0;git status"
                               ": 1700000002:12;echo a; echo b"
                               ": 1700000003:0;ls"
                               "plain command")
    ;; Most recent first, each once, without the extended prefix
    (should (equal (sw-zsh-history-candidates)
                   '("plain command" "ls" "echo a; echo b" "git status")))
    (should (equal (sw-zsh-history-candidates 2)
                   '("plain command" "ls")))))

(ert-deftest sw-eat-test-zsh-history-candidates-without-a-file ()
  (sw-test-with-temp-dir
    (let ((process-environment
           (cons (concat "HISTFILE=" (expand-file-name "missing"))
                 process-environment)))
      (should-not (sw-zsh-history-candidates)))))

(ert-deftest sw-eat-test-zsh-history-collection ()
  (let ((table (sw--zsh-history-collection
                '("git status" "ls -la" "git stash" "echo git"))))
    ;; A leading ^ keeps the lines that start with what follows it
    (should (equal (all-completions "^git" table) '("git status" "git stash")))
    (should (equal (all-completions "^" table)
                   '("git status" "ls -la" "git stash" "echo git")))
    (should (equal (all-completions "ls" table) '("ls -la")))
    (should (eq (completion-metadata-get (completion-metadata "" table nil)
                                         'display-sort-function)
                #'identity))))

;;; The shell of a remote terminal

(defconst sw-eat-test--prefix "/ssh:o'neil%s%d@host:"
  "A TRAMP prefix with what a printf format or a quote would break on.")

(defun sw-eat-test--shells ()
  "Return the POSIX shells there are here, sh at least."
  (seq-filter #'executable-find '("sh" "dash" "bash")))

(defun sw-eat-test--run (shell commands)
  "Run the init string of TRAMP in SHELL, then COMMANDS.
Return the standard output and the standard error, in a cons."
  (let ((stderr (make-temp-file "sw-eat-test-")))
    (unwind-protect
        (with-temp-buffer
          (call-process shell nil (list t stderr) nil "-c"
                        (concat (sw-eat--tramp-init-string
                                 sw-eat-test--prefix)
                                commands))
          (cons (buffer-string)
                (with-temp-buffer
                  (insert-file-contents stderr)
                  (buffer-string))))
      (delete-file stderr))))

(defun sw-eat-test--message (output)
  "Return the message to eat in OUTPUT, its handler and argument decoded."
  (when (string-match "\e]51;e;M;\\([^;\e]*\\);\\([^;\e]*\\)\e\\\\" output)
    (list (decode-coding-string
           (base64-decode-string (match-string 1 output)) 'utf-8)
          (decode-coding-string
           (base64-decode-string (match-string 2 output)) 'utf-8))))

(ert-deftest sw-eat-test-tramp-e-opens-a-file ()
  (sw-test-with-temp-dir
    (make-directory "sub dir")
    (with-temp-file "sub dir/a file.txt")
    (dolist (shell (sw-eat-test--shells))
      (ert-info ((format "In %s" shell))
        (dolist (file '("sub dir/a file.txt" "./sub dir/a file.txt"))
          (pcase-let* ((`(,output . ,errors)
                        (sw-eat-test--run
                         shell (format "e %s\n" (shell-quote-argument file))))
                       (`(,handler ,path) (sw-eat-test--message output)))
            ;; Relative to the shell's directory, behind the prefix
            (should (equal handler "find-file"))
            (should (string-prefix-p sw-eat-test--prefix path))
            (should (file-equal-p (string-remove-prefix sw-eat-test--prefix path)
                                  (expand-file-name file)))
            (should-not (string-match-p "\\[\\[\\|syntax error" errors))))
        (let ((absolute (expand-file-name "sub dir/a file.txt")))
          (should (equal (cadr (sw-eat-test--message
                                (car (sw-eat-test--run
                                      shell
                                      (format "e %s\n"
                                              (shell-quote-argument absolute))))))
                         (concat sw-eat-test--prefix absolute))))))))

(ert-deftest sw-eat-test-tramp-e-refuses ()
  (sw-test-with-temp-dir
    (dolist (shell (sw-eat-test--shells))
      (ert-info ((format "In %s" shell))
        (pcase-let ((`(,output . ,errors)
                     (sw-eat-test--run
                      shell "e missing; echo \"status $?\"; e; echo \"status $?\"\n")))
          (should-not (sw-eat-test--message output))
          (should (string-match-p "status 1\nstatus 1" output))
          (should (string-match-p "e: .*/missing: no such file" errors))
          (should (string-match-p "usage: e FILE" errors)))))))

(ert-deftest sw-eat-test-tramp-init-string-sets-term ()
  (dolist (shell (sw-eat-test--shells))
    (ert-info ((format "In %s" shell))
      ;; After what clear printed
      (should (string-suffix-p "xterm-256color\n"
                               (car (sw-eat-test--run shell "echo \"$TERM\"\n")))))))

(ert-deftest sw-eat-test-send-cd ()
  (dolist (case '(("/srv/app/" . "cd /srv/app/\n")
                  ("/srv/my app/" . "cd /srv/my\\ app/\n")
                  ;; What the shell of the remote host calls it
                  ("/ssh:host:/srv/my app/" . "cd /srv/my\\ app/\n")
                  ("/ssh:other|ssh:host:/srv/" . "cd /srv/\n")))
    (ert-info ((car case))
      (with-temp-buffer
        (let ((eat-terminal 'terminal)
              (sent nil))
          (make-process :name "sw-eat-test" :buffer (current-buffer)
                        :command '("sleep" "10") :noquery t)
          (cl-letf (((symbol-function 'eat-term-send-string)
                     (lambda (_terminal string) (push string sent))))
            (sw-eat--send-cd (current-buffer) (car case)))
          ;; What was typed already is cleared first
          (should (equal (nreverse sent) (list "\C-u" (cdr case)))))))))

(defun sw-eat-test--opened (prefix path)
  "Return what the find-file handler opens for PATH, nil if it refuses.
PREFIX is that of the terminal, nil for a local one."
  (let (opened)
    (cl-letf (((symbol-function 'find-file-other-window)
               (lambda (file &rest _) (setq opened file))))
      (with-temp-buffer
        ;; As the output of a terminal can make it
        (setq default-directory "/ssh:host:/")
        (setq sw-eat--remote-prefix prefix)
        (sw-eat-find-file-handler path)))
    opened))

(ert-deftest sw-eat-test-find-file-handler ()
  (dolist (path '("/ssh:host:/etc/hosts" "/ssh:host:/a b/c|d:e"))
    (should (equal (sw-eat-test--opened "/ssh:host:" path) path)))
  (dolist (path '(nil "" "/etc/hosts" "etc/hosts" "~/.profile"
                  "/ssh:other:/etc/hosts" "/ssh:host.other:/etc/hosts"
                  "/sudo::/etc/hosts" "/ssh:host:" "/ssh:host:relative"
                  "/ssh:other|ssh:host:/etc/hosts"
                  "/ssh:host|ssh:other:/etc/hosts"))
    (ert-info ((format "%S" path))
      (should-not (sw-eat-test--opened "/ssh:host:" path))))
  ;; A local terminal opens nothing
  (dolist (path '("/etc/hosts" "/ssh:host:/etc/hosts"))
    (should-not (sw-eat-test--opened nil path))))

(provide 'sw-eat-test)
;;; sw-eat-test.el ends here
