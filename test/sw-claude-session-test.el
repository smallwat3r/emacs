;;; sw-claude-session-test.el --- Tests of the sessions of sw-claude -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  Apart from sw-claude-test.el, which a fresh
;; Emacs loads with no module of the config.  No launcher, terminal or
;; tmux is started: processes and programs of the tests stand in for
;; them.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'sw-test-helpers)
(require 'sw-claude)

;;; Starting a session

(defun sw-claude-session-test--start (fn)
  "Call FN, which starts a session, return how it does.
A list of the settings it adds to the environment, then of the
arguments of `sw-claude--start' after the directory."
  (let ((before process-environment)
        started)
    (cl-letf (((symbol-function 'sw-claude--start)
               (lambda (_dir &rest args)
                 (setq started (list (cl-ldiff process-environment before)
                                     args)))))
      (funcall fn))
    ;; For this one session alone
    (should (eq process-environment before))
    started))

(defun sw-claude-session-test--with-options (&rest options)
  "Return how a session with OPTIONS starts, its environment and arguments."
  (sw-claude-session-test--start
   (lambda () (sw-claude-with-options options))))

(ert-deftest sw-claude-session-test-no-options ()
  (dolist (tmux '(t nil))
    (let ((sw-claude-tmux tmux))
      (should (equal (sw-claude-session-test--with-options)
                     `(nil (:tmux ,tmux)))))))

(ert-deftest sw-claude-session-test-options-that-are-settings ()
  (let ((sw-claude-tmux t))
    ;; Each opens what it says and nothing more
    (pcase-dolist (`(,option . ,settings) sw-claude-session-options)
      (unless (and settings (symbolp settings))
        (ert-info (option)
          (should (equal (sw-claude-session-test--with-options option)
                         (list (ensure-list settings) '(:tmux t)))))))
    (should (equal (car (sw-claude-session-test--with-options
                         "ssh-agent" "connectors"))
                   '("CLAUDE_AIRLOCK_SSH_AGENT=1"
                     "CLAUDE_AIRLOCK_CONNECTORS=1")))
    ;; Without the filter it would ask about nothing
    (should (member "CLAUDE_AIRLOCK_NET_FILTER=1"
                    (car (sw-claude-session-test--with-options "net-ask"))))
    (should (equal (sw-claude-session-test--with-options "no-tmux")
                   '(nil (:tmux nil))))))

(ert-deftest sw-claude-session-test-options-over-the-environment ()
  ;; As the launcher gets them, of two settings the first counts
  (cl-flet ((docker-socket (&rest options)
              (let ((process-environment
                     (append (car (apply #'sw-claude-session-test--with-options
                                         options))
                             process-environment)))
                (shell-command-to-string
                 "printf %s \"$CLAUDE_AIRLOCK_DOCKER_SOCKET\""))))
    (let ((process-environment (cons "CLAUDE_AIRLOCK_DOCKER_SOCKET=0"
                                     process-environment)))
      (should (equal (docker-socket) "0"))
      (should (equal (docker-socket "docker-socket") "1"))
      (dolist (options '(("docker-socket" "docker-socket-full")
                         ("docker-socket-full" "docker-socket")))
        (should (equal (apply #'docker-socket options) "full"))))))

(ert-deftest sw-claude-session-test-options-that-ask ()
  (let ((sw-claude-tmux t)
        (dirs '("/srv/one/" "/srv/two"))
        (more '(t nil)))
    (cl-letf (((symbol-function 'read-directory-name)
               (lambda (&rest _) (pop dirs)))
              ((symbol-function 'y-or-n-p) (lambda (_prompt) (pop more)))
              ((symbol-function 'completing-read)
               (lambda (prompt &rest _)
                 (if (string-prefix-p "Model" prompt) "opus" "high"))))
      (should (equal (car (sw-claude-session-test--with-options
                           "model" "extra-dirs-read-only" "effort"))
                     '("CLAUDE_AIRLOCK_EXTRA_DIRS_RO=/srv/one:/srv/two"
                       "CLAUDE_AIRLOCK_MODEL=opus"
                       "CLAUDE_AIRLOCK_EFFORT=high"))))))

(ert-deftest sw-claude-session-test-worktree ()
  (dolist (case '(("fix" . (:switches ("--worktree" "fix") :instance "fix"
                            :ask-instance nil :tmux nil))
                  ;; A name the session cannot have, or that Claude Code
                  ;; gives, the name of the session is read then
                  ("a:b" . (:switches ("--worktree" "a:b") :instance nil
                            :ask-instance t :tmux nil))
                  ("" . (:switches ("--worktree") :instance nil
                         :ask-instance t :tmux nil))))
    (ert-info ((format "%S" (car case)))
      (should (equal (sw-claude-session-test--start
                      (lambda ()
                        (sw-claude-worktree (car case)
                                            '("ssh-agent" "no-tmux"))))
                     (list '("CLAUDE_AIRLOCK_SSH_AGENT=1") (cdr case))))))
  ;; Nor can it have the name of another session of the project
  (let ((taken (get-buffer-create
                (sw-claude--buffer-name (sw-claude--project-dir) "fix"))))
    (unwind-protect
        (should (equal (cadr (sw-claude-session-test--start
                              (lambda () (sw-claude-worktree "fix" '("no-tmux")))))
                       '(:switches ("--worktree" "fix") :instance nil
                         :ask-instance t :tmux nil)))
      (kill-buffer taken))))

(ert-deftest sw-claude-session-test-start ()
  (sw-test-with-temp-dir
    (let ((dir (file-name-as-directory (file-truename default-directory)))
          (inhibit-message t)
          made)
      ;; Not with `let', which binds `features' as a lexical variable
      (cl-letf (((symbol-value 'features) (cons 'eat features))
                ((symbol-function 'sw-claude--check-launcher) #'ignore)
                ((symbol-function 'sw-claude--setup-terminal) #'ignore)
                ((symbol-function 'read-string) (lambda (&rest _) " second "))
                ((symbol-function 'eat-make)
                 (lambda (name _program _startfile &rest switches)
                   (make-process :name name :buffer (format "*%s*" name)
                                 :command '("sleep" "10") :noquery t)
                   (push (list default-directory
                               (getenv "CLAUDE_BUFFER_NAME")
                               (getenv "CLAUDE_AIRLOCK_TMUX")
                               switches)
                         made))))
        (unwind-protect
            (let* ((first (sw-claude--start dir :switches '("--resume")
                                            :tmux nil :display nil))
                   ;; The project has one already, this one is named
                   (second (sw-claude--start dir :tmux nil :display nil)))
              (should (equal (mapcar #'sw-claude--instance-name
                                     (list first second))
                             '("default" "second")))
              (should (equal (nreverse made)
                             `((,dir ,(buffer-name first) "0" ("--resume"))
                               (,dir ,(buffer-name second) "0" nil))))
              (should-error (sw-claude--start dir :instance "second"
                                              :display nil)
                            :type 'user-error)
              ;; One whose launcher is gone makes room
              (delete-process (get-buffer-process first))
              (sw-claude--kill-stale-buffers)
              (should (equal (sw-claude--buffers-in dir) (list second))))
          (dolist (buffer (sw-claude--buffers-in dir))
            (when-let* ((process (get-buffer-process buffer)))
              (delete-process process))
            (kill-buffer buffer)))))))

;;; Attaching a session in tmux

(defun sw-claude-session-test--attached-as (name started &rest running)
  "Return the instance that session NAME of a project is attached under.
STARTED is the instance of the buffer it started in, nil if elsewhere.
RUNNING are the instances of the buffers of the project."
  (sw-test-with-temp-dir
    (let* ((dir default-directory)
           (buffers (mapcar (lambda (instance)
                              (get-buffer-create
                               (sw-claude--buffer-name dir instance)))
                            running)))
      (unwind-protect
          (progn
            (dolist (buffer buffers)
              (make-process :name "sw-claude-session-test" :buffer buffer
                            :command '("sleep" "10") :noquery t))
            (sw-claude--attach-instance
             (sw-claude--tmux-session-make
              :name name :project dir :attached 0
              :buffer-name (and started
                                (sw-claude--buffer-name dir started)))))
        (mapc #'kill-buffer buffers)))))

(ert-deftest sw-claude-session-test-attach-instance ()
  (should (equal (sw-claude-session-test--attached-as "p-fix" "fix") "fix"))
  (should (equal (sw-claude-session-test--attached-as "p-fix" "fix" "other")
                 "fix"))
  (should (equal (sw-claude-session-test--attached-as "p-fix" nil) "p-fix"))
  ;; Taken by a buffer that runs, then its name in tmux too
  (should (equal (sw-claude-session-test--attached-as "p-fix" "fix" "fix")
                 "p-fix"))
  (should (equal (sw-claude-session-test--attached-as
                  "p-fix" "fix" "fix" "p-fix" "p-fix-2")
                 "p-fix-3")))

;;; Ending a session

(defun sw-claude-session-test--call-with-session (fn)
  "Call FN with the buffer of a session and its launcher, a process."
  (let* ((buffer (generate-new-buffer "*claude:/tmp/:test*"))
         (launcher (sw-test-start-launcher buffer))
         (inhibit-message t))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (sw-claude--watch-session))
          (funcall fn buffer launcher))
      (when (process-live-p launcher)
        (delete-process launcher))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (setq kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

(ert-deftest sw-claude-session-test-kill-waits-for-the-launcher ()
  (sw-claude-session-test--call-with-session
   (lambda (buffer launcher)
     (should-not (kill-buffer buffer))
     (should (buffer-live-p buffer))
     (should (sw-test-launcher-told-p launcher))
     ;; Once it is done, what it said is kept and the buffer goes
     (let (notified)
       (cl-letf (((symbol-function 'sw-notify)
                  (lambda (_title message) (setq notified message))))
         (with-current-buffer buffer
           (run-hook-with-args 'eat-exit-hook launcher)))
       (should (string-match-p "something to review" notified)))
     (should-not (buffer-live-p buffer))
     (with-current-buffer "*claude-airlock*"
       (should (string-search sw-test-launcher-report (buffer-string))))
     (kill-buffer "*claude-airlock*"))))

(ert-deftest sw-claude-session-test-second-kill-is-forced ()
  (sw-claude-session-test--call-with-session
   (lambda (buffer launcher)
     ;; A launcher that does not end when it is told to
     (cl-letf (((symbol-function 'signal-process) #'ignore))
       (should-not (kill-buffer buffer))
       (should (process-live-p launcher))
       (should (kill-buffer buffer)))
     (should-not (buffer-live-p buffer)))))

(ert-deftest sw-claude-session-test-kill-without-a-launcher ()
  (sw-claude-session-test--call-with-session
   (lambda (buffer launcher)
     (delete-process launcher)
     (should (kill-buffer buffer)))))

(defun sw-claude-session-test--call-in-tmux (fn)
  "Call FN with a session in tmux: its buffer, client and launcher.
The client is the process of the buffer.  The launcher is that of the
one pane of a fake tmux.  FN gets a function too, that returns the
commands this tmux was given since it was last called."
  (sw-claude-session-test--call-with-session
   (lambda (buffer client)
     (sw-test-with-temp-dir
       (let* ((log (expand-file-name "log"))
              (pane (generate-new-buffer " *sw-claude-session-test*"))
              (launcher (sw-test-start-launcher pane)))
         (unwind-protect
             (sw-test-with-fake-program "tmux"
                 (format "echo \"$6\" >> %s
[ \"$6\" = list-panes ] && echo '%%0 %d'
exit 0"
                         (shell-quote-argument log) (process-id launcher))
               (with-current-buffer buffer
                 (setq sw-claude--tmux-socket (expand-file-name "test")))
               (funcall fn buffer client launcher
                        (lambda ()
                          (when (file-exists-p log)
                            (prog1 (with-temp-buffer
                                     (insert-file-contents log)
                                     (split-string (buffer-string) "\n" t))
                              (delete-file log))))))
           (when (process-live-p launcher)
             (delete-process launcher))
           (kill-buffer pane)))))))

(ert-deftest sw-claude-session-test-kill-in-tmux ()
  (sw-claude-session-test--call-in-tmux
   (lambda (buffer client launcher commands)
     (should-not (kill-buffer buffer))
     ;; The launcher in the window, its client here would only detach
     (should (sw-test-launcher-told-p launcher))
     (should (process-live-p client))
     (should-not (member "kill-server" (funcall commands)))
     ;; Forced, the session would go on if its server did
     (should (kill-buffer buffer))
     (should (equal (funcall commands) '("kill-server"))))))

(ert-deftest sw-claude-session-test-kill-once-over-in-tmux ()
  ;; The launcher holds its window until Enter, there is no one to tell
  (sw-claude-session-test--call-in-tmux
   (lambda (buffer _client launcher commands)
     (with-current-buffer buffer
       (setq sw-claude--window-held t))
     (should (kill-buffer buffer))
     (should (process-live-p launcher))
     (should (equal (funcall commands) '("kill-server"))))))

;;; Sending to a session

(defmacro sw-claude-session-test--sent (&rest body)
  "Run BODY, return what it sends to a session, (TEXT SWITCH)."
  (declare (indent 0) (debug t))
  (let ((sent (make-symbol "sent")))
    `(let (,sent)
       (cl-letf (((symbol-function 'sw-claude--send)
                  (lambda (text &optional switch)
                    (setq ,sent (list text switch)))))
         ,@body)
       ,sent)))

(defun sw-claude-session-test--reference (text)
  "Return what is sent with a command from a file of TEXT, after its name.
Point is at the first | of TEXT, with the region up to the second one
when there are two."
  (sw-test-with-temp-dir
    (with-temp-file "file.txt")
    (let ((file (expand-file-name "file.txt")))
      (with-temp-buffer
        (insert text)
        (setq buffer-file-name file)
        (goto-char (point-min))
        (search-forward "|")
        (delete-char -1)
        (let ((start (point))
              (transient-mark-mode t))
          (when (search-forward "|" nil t)
            (delete-char -1)
            (push-mark start t t))
          (unwind-protect
              (let ((sent (car (sw-claude-session-test--sent
                                 (sw-claude-send-command-with-context "why?")))))
                (string-remove-prefix
                 (format "why?\n@%s:" (file-truename file)) sent))
            (set-buffer-modified-p nil)
            (setq buffer-file-name nil)))))))

(ert-deftest sw-claude-session-test-command-with-context ()
  (dolist (case '(("1\n2|\n3\n" . "2")
                  ("1\n|2\n3|\n4\n" . "2-3")
                  ;; Whole lines, the region ends at the start of the next
                  ("1\n|2\n3\n|4\n" . "2-3")
                  ("1\n|2\n|3\n" . "2-2")
                  ("1\n|2|\n3\n" . "2-2")
                  ("1\n|\n|3\n" . "2-2")))
    (ert-info ((format "%S" (car case)))
      (should (equal (sw-claude-session-test--reference (car case))
                     (cdr case)))))
  ;; A buffer with no file has nothing to refer to
  (with-temp-buffer
    (should (equal (sw-claude-session-test--sent
                     (sw-claude-send-command-with-context "why?" t))
                   '("why?" t)))))

(provide 'sw-claude-session-test)
;;; sw-claude-session-test.el ends here
