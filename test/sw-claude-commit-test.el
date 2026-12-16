;;; sw-claude-commit-test.el --- Tests of sw-claude-commit -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  The identity fix runs against throwaway
;; repositories, see `sw-test-with-git-repo'.  No ephemeral run is
;; started, nothing is signed.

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
        (should (equal warnings
                       '(("No git identity on the host, commit identities unchecked"
                          :warning))))))))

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

(ert-deftest sw-claude-commit-test-needs-a-repository ()
  (sw-test-with-temp-dir
    (should-error (sw-claude-commit) :type 'user-error)))

(provide 'sw-claude-commit-test)
;;; sw-claude-commit-test.el ends here
