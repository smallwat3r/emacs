;;; sw-claude-commit.el --- Ephemeral Claude runs and commits -*- lexical-binding: t -*-

;;; Commentary:
;; One-shot runs of a prompt in the Claude sandbox, through the
;; launcher's line mode, in a container that is gone once the run is
;; over, and `sw-claude-commit' built on them.  The commits a run made
;; are then given the host's git identity when the sandbox committed
;; with another one, and are signed on the host, where gpg lives.

;;; Code:

(require 'sw-lib)
(require 'sw-claude-core)
(require 'sw-claude-launcher)

(declare-function sw-pinentry-claim "sw-tools" ())

;;; Ephemeral runs

(defvar sw-claude-ephemeral-log-file
  (expand-file-name "~/.local/state/claude/ephemeral.log")
  "File where every `sw-claude-ephemeral' run is appended.")

(define-derived-mode sw-claude-ephemeral-mode sw-claude-output-mode
  "Claude-Ephemeral"
  "Major mode for the line mode of an ephemeral Claude run.
The lines are those of a chat of the launcher, prose as long as it
is, so they wrap.  A run is not started again from here, it could
commit twice: \\[quit-window] leaves."
  (setq truncate-lines nil
        word-wrap t)
  (setq-local revert-buffer-function
              (lambda (&rest _)
                (user-error "Run the command of this buffer again instead"))))

(defun sw-claude--line-mode-input (prompt)
  "Return PROMPT as the lines line mode reads it from, one prompt.
Line mode sends each line it reads as a prompt of its own, a line
ending with a backslash takes the next one with it.  A prompt that
starts with ! would be run as a command instead, it is refused."
  (when (string-match-p "\\`[[:space:]]*!" prompt)
    (error "Line mode would run this prompt as a command: %s" prompt))
  (concat (string-join (split-string prompt "\n") "\\\n") "\n"))

(defun sw-claude-ephemeral (name prompt &optional model on-success dir)
  "Run PROMPT in an ephemeral sandboxed Claude session.
Launches the launcher's line mode in a fresh Docker container that is
removed when it exits, PROMPT on its input then the end of it: line
mode leaves once Claude has done with it.  The session is unlisted
(the launcher's --unlisted): /resume and --continue pass it over, its
trace is kept as any session's.  What the session does, its tool
calls, its network and its replies, is followed in a *claude-NAME:DIR*
buffer (holding the last run), shown without being selected, and
appended on exit to `sw-claude-ephemeral-log-file'.  Runs of NAME in
different directories can go on at the same time, a second one in the
same directory is refused.  Notifies when the run finishes.  MODEL,
when non-nil, is passed to claude --model (an alias like \"sonnet\" or
a full model ID), otherwise the default model is used.  ON-SUCCESS,
when non-nil, is called after a successful run, with `default-directory'
set to the run directory.  Its argument is what the launcher reported,
nil for nothing: a run can succeed and leave files that run code on the
host, git's own among them.
DIR is that directory, the project of the current buffer when nil."
  (let* ((dir (file-name-as-directory
               (expand-file-name (or dir (sw-claude--project-dir)))))
         (default-directory dir)
         (dirname (sw-claude--dir-name dir))
         (bufname (format "*claude-%s:%s*" name dirname))
         (buffer (get-buffer-create bufname))
         (input (sw-claude--line-mode-input prompt))
         ;; Unique instance name so the container never collides with an
         ;; interactive session's claude-{project} container.  Never in
         ;; tmux: a one-shot run in the background, whose window would
         ;; wait for an Enter nobody presses.  Colours although the
         ;; output is a pipe
         (process-environment
          (append (list (format "CLAUDE_BUFFER_NAME=*claude:%s-%x*"
                                name (random #x10000))
                        "CLAUDE_AIRLOCK_TMUX=0"
                        "FORCE_COLOR=1")
                  process-environment)))
    (when (get-buffer-process buffer)
      (user-error "claude-%s is still running, see %s" name bufname))
    (with-current-buffer buffer
      (sw-claude-ephemeral-mode)
      (setq sw-claude--output-follow t)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "=== %s | %s | %s\n"
                        (format-time-string "%F %T") name default-directory))))
    (let ((proc
           (make-process
            :name (format "claude-%s" name)
            :buffer buffer
            ;; Pipes, line mode then reads the prompt as lines that are
            ;; all there, waits for each turn and writes plain lines
            :connection-type 'pipe
            :filter #'sw-claude--output-filter
            ;; Never offered by /resume or --continue
            :command (append (list sw-claude-airlock-script "--line-mode"
                                   "--unlisted"
                                   "--dangerously-skip-permissions")
                             (when model (list "--model" model)))
            :sentinel
            (lambda (proc _event)
              (when (memq (process-status proc) '(exit signal))
                (let* ((ok (zerop (process-exit-status proc)))
                       (live (buffer-live-p buffer))
                       (report (if live
                                   (with-current-buffer buffer
                                     (sw-claude--launcher-report))
                                 "Its buffer was killed, with any report")))
                  (when live
                    (when report
                      (sw-claude--show-report bufname report))
                    (sw-claude--output-filter
                     proc (format "=== exit %d\n\n" (process-exit-status proc)))
                    (with-current-buffer buffer
                      (make-directory
                       (file-name-directory sw-claude-ephemeral-log-file) t)
                      (write-region (point-min) (point-max)
                                    sw-claude-ephemeral-log-file
                                    t 'silent)))
                  (sw-notify
                   (format "Claude %s" name)
                   (if ok
                       (format "Done in %s" dirname)
                     (format "Failed, see %s" bufname)))
                  (message "claude-%s %s, output in %s"
                           name (if ok "done" "failed") bufname)
                  (when (and ok on-success)
                    (let ((default-directory dir))
                      (funcall on-success report)))))))))
      (process-send-string proc input)
      (process-send-eof proc))
    ;; Windows that already show the buffer follow the new run too
    (with-current-buffer buffer
      (goto-char (point-max))
      (dolist (window (get-buffer-window-list buffer nil t))
        (set-window-point window (point-max))))
    (display-buffer buffer)
    (message "claude-%s running, following it in %s" name bufname)))

;;; Committing

(defconst sw-claude-commit-prompt
  "Commit the changes of this repo (staged, unstaged and untracked), one \
logical commit per unrelated change, each with a clear one-line message \
and a short body when useful. Fold a change that belongs to an unpushed \
commit (git log @{upstream}.., all of them without an upstream) into it \
with an amend or a fixup and autosquash rebase. Never rewrite pushed \
commits, never push. Only commit: no linters, formatters, tests or builds, \
no file edits, even if other instructions ask for them."
  "Prompt sent to the ephemeral Claude session by `sw-claude-commit'.")

(defun sw-claude--resign-commits ()
  "Re-sign the unpushed commits on the host, where gpg lives.
The sandbox has no gpg, so its commits are made unsigned (see
claude-airlock); rewrite everything since upstream with real
signatures.  Skipped when the branch has no upstream, everything
would be unpushed and rewriting from the root is not worth it.

The rebase runs asynchronously on purpose: gpg prompts through the
Emacs pinentry server, which can only answer while the Emacs event
loop is free, a synchronous call would deadlock until gpg gives up."
  (if (zerop (call-process "git" nil nil nil
                           "rev-parse" "--verify" "-q" "@{upstream}"))
      (progn
        (sw-pinentry-claim)
        ;; git-sign-unpushed (dotfiles) aborts the rebase when signing
        ;; fails, so a missed passphrase prompt never leaves HEAD
        ;; detached.  The -C is for `sw-run-async' to say which
        ;; repository failed, several can be signing at once
        (let ((dirname (sw-claude--dir-name default-directory)))
          (sw-run-async (list "git" "-C" (expand-file-name default-directory)
                              "sign-unpushed")
                        (lambda ()
                          (message "claude-commit done in %s, commits signed"
                                   dirname)))))
    (message "claude-commit done in %s, no upstream so commits left unsigned"
             (sw-claude--dir-name default-directory))))

(defun sw-claude--git (&rest args)
  "Run git with ARGS in `default-directory'.
Return its standard output, trimmed, when it exits successfully, else
nil.  Standard error is discarded."
  (with-temp-buffer
    (when (zerop (apply #'call-process "git" nil '(t nil) nil args))
      (string-trim (buffer-string)))))

(defun sw-claude--git-identity ()
  "Return the \"Name <email>\" git commits with here on the host.
Nil when either is not configured."
  (let ((name (sw-claude--git "config" "user.name"))
        (email (sw-claude--git "config" "user.email")))
    (when (and name email)
      (format "%s <%s>" name email))))

(defun sw-claude--identity-rewrite-refused (before range)
  "Return why the commits of RANGE are not rewritten, nil when they can be.
BEFORE is the HEAD the range starts from, nil when there was none.
Not while a rebase is in progress, which the rewrite would fail on and
then abort, nor when a remote branch has any of them, nor when BEFORE
shares no history with HEAD."
  (cond
   ((seq-some (lambda (dir)
                (when-let* ((path (sw-claude--git "rev-parse" "--git-path" dir)))
                  (file-exists-p path)))
              '("rebase-merge" "rebase-apply"))
    "a rebase is in progress")
   ((not (equal (sw-claude--git "rev-list" "--count" range)
                (sw-claude--git "rev-list" "--count" range "--not" "--remotes")))
    "some of them are on a remote branch")
   ((and before (not (sw-claude--git "merge-base" before "HEAD")))
    (format "%s shares no history with HEAD" before))))

(defun sw-claude--reset-commit-identity (before)
  "Rewrite the commits since BEFORE with the host's git identity.
BEFORE is the HEAD before the session, nil to rewrite from the root.
The rebase starts from where BEFORE and HEAD meet, which also covers a
commit of before the session that it amended.  Commits are left
unsigned, as a gpg prompt would block Emacs here, signing is left to
`sw-claude--resign-commits'.  Return nil on success, else the output
of the failed rebase, which is then aborted."
  (let* ((base (and before (sw-claude--git "merge-base" before "HEAD")))
         (amend "git commit --amend --no-edit --allow-empty --reset-author")
         ;; The -c options reach the git of --exec too.  No hooks, nor
         ;; auto maintenance: both can leave a process in the background
         ;; with the output pipe open (a post-commit hook's wl-copy), and
         ;; the call would wait on it
         (args (append (list "-c" "commit.gpgsign=false"
                             "-c" "core.hooksPath=/dev/null"
                             "-c" "maintenance.auto=false" "rebase"
                             "--autostash" "--rebase-merges" "--exec" amend)
                       (if base (list base) (list "--root")))))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "git" nil t nil args))
        (prog1 (string-trim (buffer-string))
          (call-process "git" nil nil nil "rebase" "--abort"))))))

(defun sw-claude--fix-commit-identity (before)
  "Give the commits made since BEFORE the host's git identity.
BEFORE is the HEAD before the session, nil when there was none.
In the sandbox git can commit as another identity than on the host:
claude-airlock refuses to mount what a git config includes when a
session can write that config (dotfiles a session was once given),
so an includeIf for a work identity never applies there.  A forge then
refuses the push.  The commits are rewritten here, where the includes
apply, unless `sw-claude--identity-rewrite-refused' says why not, and
a warning says what was found either way."
  (let* ((identity (sw-claude--git-identity))
         (range (if before (concat before "..HEAD") "HEAD"))
         (found (and identity
                     (sw-claude--git "log" "--format=%an <%ae>%n%cn <%ce>"
                                     range)))
         (wrong (and found
                     (delete-dups
                      (seq-remove (lambda (each) (equal each identity))
                                  (split-string found "\n" t))))))
    (cond
     ((not identity)
      (display-warning
       'sw-claude
       (format "No git identity on the host, commit identities unchecked in %s"
               (sw-claude--dir-name default-directory))))
     (wrong
      (let* ((count (sw-claude--git "rev-list" "--count" range))
             (said (format "%s commit(s) of claude-commit in %s carry %s \
instead of %s"
                           count (sw-claude--dir-name default-directory)
                           (string-join wrong ", ") identity))
             (refused (sw-claude--identity-rewrite-refused before range))
             (failed (unless refused
                       (sw-claude--reset-commit-identity before))))
        (display-warning
         'sw-claude
         (cond
          (refused (format "%s, left as they are: %s" said refused))
          (failed (format "%s, rewriting them failed: %s" said failed))
          (t (format "%s, rewritten with %s (check what the sandbox \
mounts of the git config)" said identity)))
         (if (or refused failed) :error :warning)))))))

(defvar sw-claude--commits-to-review nil
  "The repositories whose new commits wait for a review of the host's files.
Each as (DIRECTORY . BEFORE), BEFORE the HEAD before the session, nil
when there was none.")

(defun sw-claude--commit-root ()
  "Return the innermost git repository of the current buffer.
Found without git, which runs programs its config names."
  (file-name-as-directory
   (file-truename (or (locate-dominating-file default-directory ".git")
                      (user-error "Not in a git repository")))))

(defun sw-claude--finish-commits (before)
  "Give the commits made since BEFORE the host's identity and signature."
  (sw-claude--fix-commit-identity before)
  (sw-claude--resign-commits))

(defun sw-claude--commits-made (root before report)
  "Finish the commits made in ROOT since BEFORE, unless there is a REPORT.
Git runs programs its config and hooks name, and REPORT can be of a
change to these.  The commits then wait for `sw-claude-commit-finish'."
  (if (not report)
      (sw-claude--finish-commits before)
    (push (cons root before) sw-claude--commits-to-review)
    (display-warning
     'sw-claude
     (format-message "The commits of claude-commit in %s are left unsigned, \
git was not run there.  Review what the sandbox reported, in \
*claude-airlock*, then `sw-claude-commit-finish' signs them"
                     (sw-claude--dir-name root)))))

(defun sw-claude-commit-finish ()
  "Finish the commits of this repository that waited for a review.
Those `sw-claude-commit' left as they were, as the sandbox had
something to report."
  (interactive)
  (let* ((default-directory (sw-claude--commit-root))
         (waiting (or (assoc default-directory sw-claude--commits-to-review)
                      (user-error "No commits wait for a review here"))))
    (when (yes-or-no-p "Reviewed what the sandbox reported, run git here? ")
      (setq sw-claude--commits-to-review
            (delq waiting sw-claude--commits-to-review))
      (sw-claude--finish-commits (cdr waiting)))))

(defun sw-claude-commit ()
  "Stage and commit the repo changes with an ephemeral sandboxed Claude.
Claude groups the changes into logical commits, never pushes and never
credits itself.  Once done, the new commits are given the host's git
identity when the sandbox committed with another one, see
`sw-claude--fix-commit-identity', and are re-signed on the host.  When
the sandbox has something to report, that waits for a review, see
`sw-claude-commit-finish', as does another run: it would only report
what it changed itself.
It runs in the git repository of this buffer, the innermost one: that
of a submodule rather than the project around it.  Several
repositories can be committed at the same time, each only once."
  (interactive)
  (let* ((root (sw-claude--commit-root))
         (default-directory root))
    (when (assoc root sw-claude--commits-to-review)
      (user-error "Commits wait for a review here, see \
`sw-claude-commit-finish'"))
    (let ((before (sw-claude--git "rev-parse" "--verify" "-q" "HEAD")))
      (sw-claude-ephemeral "commit" sw-claude-commit-prompt "sonnet"
                           (lambda (report)
                             (sw-claude--commits-made root before report))
                           root))))

(provide 'sw-claude-commit)
;;; sw-claude-commit.el ends here
