;;; sw-claude-commit-test.el --- Tests of sw-claude-commit -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  The identity fix runs against throwaway
;; repositories, see `sw-test-with-git-repo'.  The ephemeral runs are
;; those of a fake launcher, no session is started and nothing is
;; signed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'sw-test-helpers)
(require 'sw-claude-commit)

(defconst sw-claude-commit-test--sandbox '("Sandbox" . "sandbox@example.com")
  "The identity the sandbox commits as in the tests, (NAME . EMAIL).")

(defun sw-claude-commit-test--commit (message &optional identity)
  "Commit a change with MESSAGE, as IDENTITY, a (NAME . EMAIL), when given."
  (let ((process-environment
         (if identity
             (append (list (concat "GIT_AUTHOR_NAME=" (car identity))
                           (concat "GIT_AUTHOR_EMAIL=" (cdr identity))
                           (concat "GIT_COMMITTER_NAME=" (car identity))
                           (concat "GIT_COMMITTER_EMAIL=" (cdr identity)))
                     process-environment)
           process-environment)))
    (write-region (concat message "\n") nil "file.txt" t 'silent)
    (sw-test-git "add" "file.txt")
    (sw-test-git "commit" "-q" "-m" message)))

(defun sw-claude-commit-test--identities ()
  "Return the identities the commits of HEAD carry, author and committer."
  (delete-dups
   (split-string (sw-test-git "log" "--format=%an <%ae>%n%cn <%ce>")
                 "\n" t)))

(defun sw-claude-commit-test--subjects ()
  "Return the subjects of the commits of HEAD, the latest first."
  (split-string (sw-test-git "log" "--format=%s") "\n" t))

(defmacro sw-claude-commit-test--warnings (&rest body)
  "Run BODY, return the warnings it displayed as (MESSAGE LEVEL)."
  (declare (indent 0) (debug t))
  (let ((warnings (make-symbol "warnings")))
    `(let (,warnings)
       (cl-letf (((symbol-function 'display-warning)
                  (lambda (_type message &optional level _buffer)
                    (push (list message (or level :warning)) ,warnings))))
         ,@body)
       (nreverse ,warnings))))

(defun sw-claude-commit-test--rewritten (before)
  "Fix the identity of the commits since BEFORE, check it says it did.
That is one warning, at the level that says the commits were rewritten."
  (should (equal (mapcar #'cadr (sw-claude-commit-test--warnings
                                  (sw-claude--fix-commit-identity before)))
                 '(:warning))))

;;; Line mode's input

(ert-deftest sw-claude-commit-test-line-mode-input ()
  (should (equal (sw-claude--line-mode-input "hello") "hello\n"))
  ;; One prompt, its line breaks escaped
  (should (equal (sw-claude--line-mode-input "one\ntwo") "one\\\ntwo\n"))
  ;; Line mode would run these as commands
  (should-error (sw-claude--line-mode-input "!rm -rf ."))
  (should-error (sw-claude--line-mode-input "  \n!ls")))

;;; Ephemeral runs

(defun sw-claude-commit-test--ephemeral-buffer (dir)
  "Return the buffer of the ephemeral run \"test\" in DIR, nil for none."
  (get-buffer (format "*claude-test:%s*" (sw-claude--dir-name dir))))

(defun sw-claude-commit-test--wait (process)
  "Wait for PROCESS to exit and its sentinel to have run."
  (with-timeout (5 (error "%s is still running" process))
    (while (process-live-p process)
      (accept-process-output process 0.05)))
  ;; The sentinel runs once more is read, after the status changed
  (accept-process-output nil 0.05))

(ert-deftest sw-claude-commit-test-ephemeral-runs-of-several-directories ()
  (sw-test-with-temp-dir
    (let* ((one (file-name-as-directory (expand-file-name "one")))
           (two (file-name-as-directory (expand-file-name "two")))
           (link (expand-file-name "link"))
           (sw-claude-ephemeral-log-file (expand-file-name "log/runs.log"))
           done)
      (make-directory one)
      (make-directory two)
      (make-symbolic-link one link)
      (cl-letf (((symbol-function 'sw-notify) #'ignore)
                ((symbol-function 'display-buffer) #'ignore))
        ;; Runs until its directory has a file named "end"
        (sw-test-with-fake-program "launcher"
            "read -r prompt; echo \"ran $prompt\"
while [ ! -e end ]; do sleep 0.05; done"
          (let* ((sw-claude-airlock-script "launcher")
                 (start (lambda (dir prompt)
                          (sw-claude-ephemeral
                           "test" prompt nil
                           (lambda (_report) (push default-directory done))
                           dir)
                          (get-buffer-process
                           (sw-claude-commit-test--ephemeral-buffer dir))))
                 (first (funcall start one "first"))
                 (second (funcall start two "second")))
            (unwind-protect
                (progn
                  (should (process-live-p first))
                  (should (process-live-p second))
                  (should-not (eq (process-buffer first)
                                  (process-buffer second)))
                  ;; Not twice in a directory, whatever path leads to it
                  (should-error (funcall start one "again") :type 'user-error)
                  (should-error (funcall start link "again") :type 'user-error)
                  ;; Each ends on its own, in its own directory
                  (write-region "" nil (expand-file-name "end" two) nil 'silent)
                  (sw-claude-commit-test--wait second)
                  (should (equal done (list two)))
                  (should (process-live-p first))
                  (write-region "" nil (expand-file-name "end" one) nil 'silent)
                  (sw-claude-commit-test--wait first)
                  (should (equal done (list one two)))
                  (dolist (run `((,first . "first") (,second . "second")))
                    (with-current-buffer (process-buffer (car run))
                      (should (equal (seq-filter
                                      (lambda (line)
                                        (string-prefix-p "ran " line))
                                      (split-string (buffer-string) "\n"))
                                     (list (concat "ran " (cdr run)))))))
                  ;; Once done, the directory is free for another run
                  (sw-claude-commit-test--wait (funcall start link "again")))
              (dolist (dir (list one two))
                (when-let* ((buffer (sw-claude-commit-test--ephemeral-buffer
                                     dir)))
                  (when-let* ((process (get-buffer-process buffer)))
                    (set-process-sentinel process #'ignore)
                    (delete-process process))
                  (kill-buffer buffer))))))))))

;;; The host's identity

(ert-deftest sw-claude-commit-test-git-identity ()
  (sw-test-with-git-repo
    (should (equal (sw-claude--git-identity) sw-test-host-identity))
    (sw-test-git "config" "--unset" "user.email")
    (should-not (sw-claude--git-identity))))

(ert-deftest sw-claude-commit-test-rewrites-the-sandbox-commits ()
  (sw-test-with-git-repo
    (sw-claude-commit-test--commit "base")
    (let ((before (sw-test-git "rev-parse" "HEAD")))
      (sw-claude-commit-test--commit "one" sw-claude-commit-test--sandbox)
      (sw-claude-commit-test--commit "two" sw-claude-commit-test--sandbox)
      (let ((warnings (sw-claude-commit-test--warnings
                        (sw-claude--fix-commit-identity before))))
        (should (equal (sw-claude-commit-test--identities)
                       (list sw-test-host-identity)))
        (should (equal (sw-claude-commit-test--subjects) '("two" "one" "base")))
        ;; What came before the session is left as it was
        (should (equal (sw-test-git "rev-parse" "HEAD~2") before))
        (should (= (length warnings) 1))
        (should (string-match-p "\\`2 commit(s) .* rewritten with"
                                (car (car warnings))))
        (should (eq (cadr (car warnings)) :warning))))))

(ert-deftest sw-claude-commit-test-rewrites-from-the-root ()
  ;; A repository with no commit before the session
  (sw-test-with-git-repo
    (sw-claude-commit-test--commit "first" sw-claude-commit-test--sandbox)
    (sw-claude-commit-test--commit "second" sw-claude-commit-test--sandbox)
    (sw-claude-commit-test--rewritten nil)
    (should (equal (sw-claude-commit-test--identities)
                   (list sw-test-host-identity)))
    (should (equal (sw-claude-commit-test--subjects) '("second" "first")))))

(ert-deftest sw-claude-commit-test-rewrites-an-amended-commit ()
  ;; The session amended the last commit from before it
  (sw-test-with-git-repo
    (sw-claude-commit-test--commit "base")
    (let ((base (sw-test-git "rev-parse" "HEAD")))
      (sw-claude-commit-test--commit "mine")
      (let ((before (sw-test-git "rev-parse" "HEAD")))
        (let ((process-environment
               (append (list "GIT_COMMITTER_NAME=Sandbox"
                             "GIT_COMMITTER_EMAIL=sandbox@example.com")
                       process-environment)))
          (sw-test-git "commit" "-q" "--amend" "-m" "mine amended"))
        (should (member "Sandbox <sandbox@example.com>"
                        (sw-claude-commit-test--identities)))
        (sw-claude-commit-test--rewritten before)
        (should (equal (sw-claude-commit-test--identities)
                       (list sw-test-host-identity)))
        (should (equal (sw-claude-commit-test--subjects)
                       '("mine amended" "base")))
        (should (equal (sw-test-git "rev-parse" "HEAD~1") base))))))

(ert-deftest sw-claude-commit-test-keeps-uncommitted-changes ()
  (sw-test-with-git-repo
    (sw-claude-commit-test--commit "base")
    (let ((before (sw-test-git "rev-parse" "HEAD")))
      (sw-claude-commit-test--commit "one" sw-claude-commit-test--sandbox)
      (write-region "not committed\n" nil "file.txt" t 'silent)
      (sw-claude-commit-test--rewritten before)
      (should (equal (sw-claude-commit-test--identities)
                     (list sw-test-host-identity)))
      (should (equal (sw-test-git "status" "--porcelain") "M file.txt"))
      (should (string-suffix-p "not committed\n"
                               (with-temp-buffer
                                 (insert-file-contents "file.txt")
                                 (buffer-string)))))))

(ert-deftest sw-claude-commit-test-leaves-the-right-identity ()
  (sw-test-with-git-repo
    (sw-claude-commit-test--commit "base")
    (let ((before (sw-test-git "rev-parse" "HEAD")))
      (sw-claude-commit-test--commit "one")
      (let ((head (sw-test-git "rev-parse" "HEAD")))
        (should-not (sw-claude-commit-test--warnings
                      (sw-claude--fix-commit-identity before)))
        (should (equal (sw-test-git "rev-parse" "HEAD") head))))))

;;; What is not rewritten

(defun sw-claude-commit-test--refused (setup reason)
  "Check that a sandbox commit is left as it is once SETUP has run.
SETUP is called in the repository after the commit, REASON is a
regexp of the warning that says why."
  (sw-test-with-git-repo
    (sw-claude-commit-test--commit "base")
    (let ((before (sw-test-git "rev-parse" "HEAD")))
      (sw-claude-commit-test--commit "one" sw-claude-commit-test--sandbox)
      (funcall setup)
      (let ((head (sw-test-git "rev-parse" "HEAD"))
            (warnings (sw-claude-commit-test--warnings
                        (sw-claude--fix-commit-identity before))))
        (should (equal (sw-test-git "rev-parse" "HEAD") head))
        (should (member (format "%s <%s>"
                                (car sw-claude-commit-test--sandbox)
                                (cdr sw-claude-commit-test--sandbox))
                        (sw-claude-commit-test--identities)))
        (should (= (length warnings) 1))
        (should (string-match-p reason (car (car warnings))))
        (should (eq (cadr (car warnings)) :error))))))

(ert-deftest sw-claude-commit-test-refuses-pushed-commits ()
  (sw-claude-commit-test--refused
   (lambda () (sw-test-git "update-ref" "refs/remotes/origin/main" "HEAD"))
   "left as they are: some of them are on a remote branch"))

(ert-deftest sw-claude-commit-test-refuses-during-a-rebase ()
  (sw-claude-commit-test--refused
   (lambda () (make-directory (sw-test-git "rev-parse" "--git-path"
                                           "rebase-merge")))
   "left as they are: a rebase is in progress"))

(ert-deftest sw-claude-commit-test-reports-a-failed-rewrite ()
  ;; Another git holds the index, the rebase cannot start
  (sw-claude-commit-test--refused
   (lambda () (write-region "" nil (sw-test-git "rev-parse" "--git-path"
                                                "index.lock")))
   "rewriting them failed: .*index\\.lock"))

(ert-deftest sw-claude-commit-test-without-a-host-identity ()
  (sw-test-with-git-repo
    (sw-claude-commit-test--commit "base")
    (let ((before (sw-test-git "rev-parse" "HEAD")))
      (sw-claude-commit-test--commit "one" sw-claude-commit-test--sandbox)
      (sw-test-git "config" "--unset" "user.name")
      (let ((head (sw-test-git "rev-parse" "HEAD"))
            (warnings (sw-claude-commit-test--warnings
                        (sw-claude--fix-commit-identity before))))
        (should (equal (sw-test-git "rev-parse" "HEAD") head))
        (should (= (length warnings) 1))
        (should (string-match-p
                 "\\`No git identity on the host, .* unchecked in "
                 (car (car warnings))))
        (should (eq (cadr (car warnings)) :warning))))))

;;; The command

(ert-deftest sw-claude-commit-test-runs-in-the-repository ()
  (sw-test-with-git-repo
    (make-directory "sub")
    (let ((root default-directory)
          (default-directory (expand-file-name "sub/"))
          args)
      (cl-letf (((symbol-function 'sw-claude-ephemeral)
                 (lambda (&rest given) (setq args given))))
        (sw-claude-commit))
      (should (equal (nth 0 args) "commit"))
      (should (functionp (nth 3 args)))
      (should (file-equal-p (nth 4 args) root)))))

(defun sw-claude-commit-test--run (script)
  "Run `sw-claude-commit' here with a launcher that is the shell SCRIPT.
Return the warnings, once the run is over."
  (let ((sw-claude-ephemeral-log-file (make-temp-file "sw-test-log-")))
    (unwind-protect
        (sw-claude-commit-test--warnings
          (cl-letf (((symbol-function 'sw-notify) #'ignore)
                    ((symbol-function 'display-buffer) #'ignore)
                    ((symbol-function 'sw-claude--resign-commits) #'ignore))
            (sw-test-with-fake-program "launcher"
                (concat "cat > /dev/null\n" script)
              (let ((sw-claude-airlock-script "launcher")
                    (inhibit-message t))
                (sw-claude-commit)
                (let ((buffer (get-buffer
                               (format "*claude-commit:%s*"
                                       (sw-claude--dir-name
                                        default-directory)))))
                  (sw-claude-commit-test--wait (get-buffer-process buffer))
                  (kill-buffer buffer))))))
      (delete-file sw-claude-ephemeral-log-file))))

(defconst sw-claude-commit-test--session
  "echo two >> file.txt
git -c user.name=Sandbox -c user.email=sandbox@example.com commit -qam two\n"
  "A launcher script whose session commits as the sandbox.")

(ert-deftest sw-claude-commit-test-finishes-what-has-no-report ()
  (sw-test-with-git-repo
    (let ((sw-claude--commits-to-review nil))
      (sw-claude-commit-test--commit "one")
      (sw-claude-commit-test--run sw-claude-commit-test--session)
      (should-not sw-claude--commits-to-review)
      (should (equal (sw-claude-commit-test--subjects) '("two" "one")))
      (should (equal (sw-claude-commit-test--identities)
                     (list sw-test-host-identity))))))

(ert-deftest sw-claude-commit-test-runs-no-git-before-a-review ()
  (sw-test-with-git-repo
    (let* ((sw-claude--commits-to-review nil)
           ;; What the session leaves in the config of git for the host to run
           (ran (expand-file-name ".git/ran"))
           (planted (expand-file-name ".git/planted")))
      (sw-claude-commit-test--commit "one")
      (write-region (format "#!/bin/sh\necho ran >> %s\n" ran)
                    nil planted nil 'silent)
      (set-file-modes planted #o700)
      (let ((warnings (sw-claude-commit-test--run
                       (concat sw-claude-commit-test--session
                               "git config core.fsmonitor " planted "\n"
                               "echo 'claude-airlock: .git/config changed'"))))
        (should (= (length warnings) 1))
        (should (string-match-p "left unsigned" (caar warnings))))
      (should-not (file-exists-p ran))
      ;; Nor does another run, which would have nothing to report
      (should-error (sw-claude-commit) :type 'user-error)
      ;; Not finished unless reviewed
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (sw-claude-commit-finish))
      (should-not (file-exists-p ran))
      (should sw-claude--commits-to-review)
      ;; Reviewed, and put right
      (sw-test-git "config" "--unset" "core.fsmonitor")
      (cl-letf (((symbol-function 'yes-or-no-p) #'always)
                ((symbol-function 'sw-claude--resign-commits) #'ignore))
        (should (sw-claude-commit-test--warnings (sw-claude-commit-finish))))
      (should (equal (sw-claude-commit-test--identities)
                     (list sw-test-host-identity)))
      (should-not sw-claude--commits-to-review)
      (should-error (sw-claude-commit-finish) :type 'user-error))))

(ert-deftest sw-claude-commit-test-needs-a-repository ()
  (sw-test-with-temp-dir
    (should-error (sw-claude-commit) :type 'user-error)))

(provide 'sw-claude-commit-test)
;;; sw-claude-commit-test.el ends here
