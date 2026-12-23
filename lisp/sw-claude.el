;;; sw-claude.el --- Claude Code integration -*- lexical-binding: t -*-

;;; Commentary:
;; Claude Code sessions for AI-assisted coding, each in an eat buffer.
;; Claude runs inside a Docker sandbox via the claude-airlock launcher
;; (from the claude-airlock repository), which mounts the project
;; directory, shares the login and the git config, and keeps a record
;; of what each session did.  This is the entry point, with the
;; sessions themselves: starting them, with options or in a worktree,
;; ending them so that the launcher's checks run, sending them regions,
;; files and commands, the sandbox shell, and reaching the sessions
;; that run in tmux.  The rest is in modules of its own, each loading
;; only those it is built on:
;;
;; - sw-claude-core: settings, project directory, buffer names, reports
;; - sw-claude-tmux: the sessions in tmux
;; - sw-claude-eat: the eat terminal of a session
;; - sw-claude-launcher: its output, the image, egress filter and trace
;; - sw-claude-copy: cleaning what is copied from a session
;; - sw-claude-commit: ephemeral runs and `sw-claude-commit', which
;;   init.el loads on its own

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'transient)
(require 'sw-lib)
(require 'sw-eat)
(require 'sw-claude-core)
(require 'sw-claude-tmux)
(require 'sw-claude-eat)
(require 'sw-claude-launcher)

(defvar eat-terminal)
(defvar eat-kill-buffer-on-exit)
(declare-function eat-make "eat"
                  (name program &optional startfile &rest switches))
(declare-function eat-term-send-string-as-yank "eat" (terminal args))

;;; Ending a session

;; Killing the buffer of a session, or its process, takes the launcher
;; down with it: the check of what the session left behind and the
;; records of its sidecars are then left to the next launch, and what
;; the launcher has to say goes nowhere.  Told to end with SIGTERM it
;; stops the container and ends as after any session, so that is how
;; a session is ended here, and what it reports is kept.

(defun sw-claude--end-session (buffer)
  "Tell the launcher of BUFFER to end its session.
Return non-nil when it was told, BUFFER is then killed once the
launcher is done.  Return nil when no launcher runs there, or when
it was told before: the caller is free to kill BUFFER outright,
which is how a session that does not end is forced.  In tmux the
launcher is the one in the tmux window, and a forced end ends its
tmux server: killing BUFFER alone would only detach from it."
  (let ((proc (get-buffer-process buffer)))
    (when (process-live-p proc)
      (with-current-buffer buffer
        (let ((socket (sw-claude--tmux-socket-of buffer)))
          (if (or sw-claude--ending sw-claude--window-held)
              (progn
                (when socket
                  (sw-claude--tmux socket "kill-server"))
                nil)
            (when-let* ((launcher (if socket
                                      (cdr (sw-claude--tmux-pane socket))
                                    proc)))
              (setq sw-claude--ending t
                    sw-claude--kill-on-exit t)
              (signal-process launcher 'SIGTERM)
              (message "Ending %s, the sandbox checks what it left behind..."
                       (buffer-name buffer))
              t)))))))

(defun sw-claude--kill-buffer-query ()
  "Keep the current buffer until the launcher of its session is done.
For `kill-buffer-query-functions'."
  (not (sw-claude--end-session (current-buffer))))

(defun sw-claude--session-ended (_proc)
  "Keep what the launcher said when the session of this buffer ended.
For `eat-exit-hook'.  In tmux that was taken from its window, see
`sw-claude--window-held', and the buffer goes either way: the session
is over, or goes on without it, detached."
  (let ((buffer (current-buffer))
        (name (buffer-name)))
    (if-let* ((socket sw-claude--tmux-socket))
        (progn
          (unless sw-claude--window-held
            (message (if (sw-claude--tmux-alive-p socket)
                         "%s detached, its session goes on in tmux, \
`sw-claude-select-session' attaches it again"
                       "%s ended")
                     name))
          (setq sw-claude--kill-on-exit t))
      (let ((report (sw-claude--launcher-report)))
        (cond (report (sw-claude--show-report name report))
              (sw-claude--ending
               (message "%s ended, the sandbox has nothing to report"
                        name)))))
    (when sw-claude--kill-on-exit
      (kill-buffer buffer))))

(defun sw-claude--watch-session (&optional tmux)
  "End the session of the current eat buffer through its launcher.
TMUX non-nil when the launcher runs that session in tmux."
  (setq sw-claude--tmux-expected tmux)
  (when tmux
    (sw-claude--look-for-tmux (current-buffer)))
  (add-hook 'eat-exit-hook #'sw-claude--session-ended 90 t)
  (add-hook 'kill-buffer-query-functions
            #'sw-claude--kill-buffer-query nil t))

;;; Sessions

(defvar sw-claude--elsewhere (make-hash-table :test #'equal)
  "The Claude buffer of another project picked for a directory with none.")

(defun sw-claude-display-buffer-full-frame (buffer)
  "Display BUFFER, that of a Claude session, return its window.
If only one window exists, use full frame.
If in a split view, display in the current window."
  (display-buffer buffer
                  (if (one-window-p)
                      '((display-buffer-full-frame))
                    '((display-buffer-same-window)))))

(defun sw-claude--not-running ()
  "Say that no Claude session runs."
  (message "Claude is not running"))

(defun sw-claude--check-launcher ()
  "Signal a `user-error' unless the launcher and Docker are there."
  (unless (file-executable-p sw-claude-airlock-script)
    (user-error "No claude-airlock launcher at %s" sw-claude-airlock-script))
  (unless (executable-find "docker")
    (user-error "No docker on `exec-path', the sandbox needs it")))

(defun sw-claude--read-instance (dir taken)
  "Read the name of a new session in DIR, none of TAKEN.
The launcher names the session after it, which takes no colon."
  (let (name)
    (while (not name)
      (let ((input (string-trim
                    (read-string
                     (format "Session name for %s%s: "
                             (abbreviate-file-name dir)
                             (if taken
                                 (format " (running: %s)"
                                         (string-join taken ", "))
                               ""))))))
        (cond ((string-empty-p input)
               (message "A session needs a name")
               (sit-for 1))
              ((string-match-p "[:*]" input)
               (message "A session name takes no : or *")
               (sit-for 1))
              ((member input taken)
               (message "%s runs already" input)
               (sit-for 1))
              (t (setq name input)))))
    name))

(defun sw-claude--kill-stale-buffers ()
  "Kill the Claude buffers whose launcher is gone."
  (dolist (buffer (sw-claude--all-buffers))
    (unless (get-buffer-process buffer)
      (kill-buffer buffer))))

(cl-defun sw-claude--start (dir &key switches instance ask-instance
                                (tmux sw-claude-tmux) (display t))
  "Start a Claude session in DIR, return its buffer.
SWITCHES go to the launcher.  INSTANCE names the session among those
of DIR, read when not given and DIR has one already, or ASK-INSTANCE
is non-nil, else \"default\".  TMUX non-nil runs it in tmux, see
`sw-claude-tmux'.  DISPLAY non-nil shows and selects its window,
before the launcher starts: eat sizes the terminal from it, and
starts at 80x24 without one."
  (sw-claude--check-launcher)
  (require 'eat)
  (sw-claude--kill-stale-buffers)
  (let* ((dir (file-name-as-directory (file-truename dir)))
         (instance
          (or instance
              (let ((taken (mapcar #'sw-claude--instance-name
                                   (sw-claude--buffers-in dir))))
                (if (or taken ask-instance)
                    (sw-claude--read-instance dir taken)
                  "default"))))
         (name (sw-claude--buffer-name dir instance))
         (default-directory dir))
    (when (get-buffer-process name)
      (user-error "%s runs already" name))
    (let ((buffer (get-buffer-create name)))
      (when-let* ((display)
                  (window (sw-claude-display-buffer-full-frame buffer)))
        (select-window window))
      ;; The buffer outlives its launcher, so that what the launcher
      ;; said is kept, see `sw-claude--session-ended'.  No adaptive
      ;; read buffering, it makes the TUI flicker while Claude works
      (let ((eat-kill-buffer-on-exit nil)
            (process-adaptive-read-buffering nil)
            (process-environment
             (append (list (concat "CLAUDE_BUFFER_NAME=" name)
                           (format "CLAUDE_AIRLOCK_TMUX=%d" (if tmux 1 0)))
                     process-environment)))
        (apply #'eat-make (substring name 1 -1)
               sw-claude-airlock-script nil switches))
      (with-current-buffer buffer
        (sw-claude--setup-terminal)
        (sw-claude--watch-session tmux))
      buffer)))

(defun sw-claude ()
  "Start a Claude session in the project of this buffer.
Named when the project has one already."
  (interactive)
  (sw-claude--start (sw-claude--project-dir)))

(defun sw-claude-in-directory (dir)
  "Start a Claude session in DIR."
  (interactive "DStart Claude in: ")
  (sw-claude--start dir))

(defun sw-claude-new-instance ()
  "Start a Claude session in the project of this buffer, named first."
  (interactive)
  (sw-claude--start (sw-claude--project-dir) :ask-instance t))

(defun sw-claude-continue ()
  "Start a Claude session that goes on with the last of this project."
  (interactive)
  (sw-claude--start (sw-claude--project-dir) :switches '("--continue")))

(defun sw-claude-resume ()
  "Start a Claude session that resumes one of this project, picked in it."
  (interactive)
  (sw-claude--start (sw-claude--project-dir) :switches '("--resume")))

(defun sw-claude--session-buffer ()
  "Return the buffer of the Claude session the current buffer works with.
That of its project, picked when it has several: its Claude buffers
and its sessions in tmux that no buffer shows are offered together,
each said to be in tmux or not, and one in tmux that is picked is
attached in a new buffer.  So is the one session of the project when
it has no buffer.  A project with none works with a session of
another, picked once, then remembered for as long as it runs.  Nil
when none runs."
  (let* ((dir (sw-claude--project-dir))
         (choices (sw-claude--choices (sw-claude--buffers-in dir)
                                      (sw-claude--detached-sessions dir)
                                      t)))
    (if choices
        (sw-claude--chosen-buffer
         (sw-claude--choose (format "Claude session of %s: "
                                    (abbreviate-file-name dir))
                            choices))
      (let ((remembered (gethash dir sw-claude--elsewhere)))
        (if (and (buffer-live-p remembered) (get-buffer-process remembered))
            remembered
          (remhash dir sw-claude--elsewhere)
          (when-let* ((choice
                       (sw-claude--choose
                        (format "No Claude session in %s, use: "
                                (abbreviate-file-name dir))
                        (sw-claude--choices (sw-claude--all-buffers)
                                            (sw-claude--detached-sessions))
                        t))
                      (buffer (sw-claude--chosen-buffer choice)))
            (puthash dir buffer sw-claude--elsewhere)
            buffer))))))

(defun sw-claude-toggle ()
  "Show or hide the window of a Claude session of this project.
Shown in the whole frame when it would be the only window, and
selected."
  (interactive)
  (if-let* ((buffer (sw-claude--session-buffer)))
      (if-let* ((window (get-buffer-window buffer)))
          (if (eq window (frame-root-window (window-frame window)))
              (switch-to-prev-buffer window)
            (delete-window window))
        (when-let* ((window (sw-claude-display-buffer-full-frame buffer)))
          (select-window window)))
    (sw-claude--not-running)))

(defun sw-claude-kill ()
  "End a Claude session of this project, see `sw-claude--end-session'.
Asked again of a session told to end before, it is forced."
  (interactive)
  (if-let* ((buffer (sw-claude--session-buffer)))
      (when (yes-or-no-p (format "End %s? " (buffer-name buffer)))
        (kill-buffer buffer))
    (sw-claude--not-running)))

;;; Sending to a session

(defconst sw-claude-large-buffer-threshold 100000
  "Characters of a buffer that `sw-claude-send-region' sends without asking.")

(defvar sw-claude--command-history nil
  "What was sent to Claude sessions with `sw-claude-send-command'.")

(defun sw-claude--file-reference (file &optional lines)
  "Return the @ reference of FILE, at LINES when non-nil.
The path is the true one on the host, as the sandbox mounts the
project where the host has it, which also holds for a session that
runs in a worktree of the project."
  (concat "@" (file-local-name (file-truename file))
          (and lines (concat ":" lines))))

(defun sw-claude--region-lines ()
  "Return the lines of the region, as FIRST-LAST.
A region of whole lines ends at the start of the line after them, which
is not one of its own."
  (let ((beg (region-beginning))
        (end (region-end)))
    (format "%d-%d"
            (line-number-at-pos beg t)
            (line-number-at-pos (if (and (> end beg)
                                         (eq (char-before end) ?\n))
                                    (1- end)
                                  end)
                                t))))

(defun sw-claude--send (text &optional switch)
  "Send TEXT to a Claude session of this project, then Enter.
TEXT goes as a paste, so that its line breaks do not each send a
line, which takes a session that is up: one in tmux that is still
starting, or was just attached, is refused.  SWITCH non-nil selects
the window of the session, else it is shown."
  (if-let* ((buffer (sw-claude--session-buffer)))
      (with-current-buffer buffer
        (unless (bound-and-true-p eat-terminal)
          (user-error "The session of %s is over" (buffer-name)))
        ;; Until the launcher is the tmux client, what is sent goes as
        ;; typed input, a line break as Enter
        (when (and sw-claude--tmux-expected
                   (not (sw-claude--tmux-socket-of buffer)))
          (display-buffer buffer)
          (user-error "%s is starting, send again once it is up"
                      (buffer-name)))
        (sw-eat--follow-cursor)
        (eat-term-send-string-as-yank eat-terminal (list text))
        ;; The paste is taken before Enter comes
        (sit-for 0.1)
        (sw-eat--send "\r")
        (if switch
            (pop-to-buffer buffer)
          (display-buffer buffer)))
    (sw-claude--not-running)))

(defun sw-claude--with-instructions (instructions text)
  "Return TEXT, after INSTRUCTIONS when they are not nil."
  (if instructions
      (format "%s\n\n%s" instructions text)
    text))

(defun sw-claude-send-region (&optional arg)
  "Send the region to a Claude session of this project, else the buffer.
A buffer of more than `sw-claude-large-buffer-threshold' characters
asks first.  With a prefix ARG instructions are read, to go ahead of
the text, with two the window of the session is selected too."
  (interactive "P")
  (let* ((text (cond ((use-region-p)
                      (buffer-substring-no-properties (region-beginning)
                                                      (region-end)))
                     ((or (<= (buffer-size) sw-claude-large-buffer-threshold)
                          (yes-or-no-p "The buffer is large, send it all? "))
                      (buffer-substring-no-properties (point-min) (point-max)))
                     (t (user-error "Nothing sent"))))
         (instructions (when arg (read-string "Instructions for Claude: "))))
    (sw-claude--send (sw-claude--with-instructions instructions text)
                     (equal arg '(16)))))

(defun sw-claude-send-command (command &optional switch)
  "Send COMMAND to a Claude session of this project.
With a prefix argument SWITCH, the window of the session is selected."
  (interactive (list (read-string "Claude command: " nil
                                  'sw-claude--command-history)
                     current-prefix-arg))
  (sw-claude--send command switch))

(defun sw-claude-send-command-with-context (command &optional switch)
  "Send COMMAND to a Claude session of this project, with where point is.
The file of this buffer and the line at point follow it, the lines of
the region when it is active.  With a prefix argument SWITCH, the
window of the session is selected."
  (interactive (list (read-string "Claude command: " nil
                                  'sw-claude--command-history)
                     current-prefix-arg))
  (sw-claude--send
   (if buffer-file-name
       (format "%s\n%s" command
               (sw-claude--file-reference
                buffer-file-name
                (if (use-region-p)
                    (sw-claude--region-lines)
                  (number-to-string (line-number-at-pos nil t)))))
     command)
   switch))

(defun sw-claude-send-buffer-file (&optional arg)
  "Send the file of this buffer to a Claude session of this project.
With a prefix ARG instructions are read, to go ahead of it, with two
the window of the session is selected too."
  (interactive "P")
  (let ((file (or buffer-file-name
                  (user-error "This buffer visits no file")))
        (instructions (when arg (read-string "Instructions for Claude: "))))
    (sw-claude--send (sw-claude--with-instructions
                      instructions (sw-claude--file-reference file))
                     (equal arg '(16)))))

(defun sw-claude-cycle-mode ()
  "Cycle the permission mode of a Claude session of this project.
Shift+Tab, as Claude Code's own UI takes it, and the session is shown
to see which mode it is in.  Line mode has `/mode' instead."
  (interactive)
  (if-let* ((buffer (sw-claude--session-buffer)))
      (progn
        (with-current-buffer buffer
          (sw-eat--send "\e[Z"))
        (display-buffer buffer))
    (sw-claude--not-running)))

;;; The sandbox shell and sessions with options

(defun sw-claude-shell ()
  "Open bash in the sandbox of the current project.
The same container a Claude session gets, to look around in it."
  (interactive)
  (require 'eat)
  (let* ((default-directory (sw-claude--project-dir))
         (name (format "claude-shell:%s"
                       (abbreviate-file-name
                        (directory-file-name default-directory))))
         ;; `sw-claude--session-ended' kills the buffer instead, after
         ;; it took what the launcher said
         (eat-kill-buffer-on-exit nil)
         ;; A shell to look around in, never in tmux
         (process-environment (cons "CLAUDE_AIRLOCK_TMUX=0"
                                    process-environment))
         (buffer (get-buffer-create (format "*%s*" name)))
         (fresh (not (get-buffer-process buffer))))
    ;; Shown before the shell starts, eat sizes the terminal from the
    ;; window of its buffer and starts at 80x24 without one
    (pop-to-buffer buffer)
    (eat-make name sw-claude-airlock-script nil "--shell")
    (when fresh
      (with-current-buffer buffer
        (sw-claude--watch-session)
        (setq sw-claude--kill-on-exit t)))))

(defconst sw-claude-session-options
  '(("extra-dirs" . dirs)
    ("extra-dirs-read-only" . dirs-ro)
    ("worktree" . worktree)
    ("model" . model)
    ("effort" . effort)
    ("net-filter" . "CLAUDE_AIRLOCK_NET_FILTER=1")
    ;; The filter asks before it refuses a host, so it needs the filter
    ("net-ask" . ("CLAUDE_AIRLOCK_NET_FILTER=1" "CLAUDE_AIRLOCK_NET_ASK=1"))
    ("ssh-agent" . "CLAUDE_AIRLOCK_SSH_AGENT=1")
    ("connectors" . "CLAUDE_AIRLOCK_CONNECTORS=1")
    ;; Ahead of the plain socket: of two settings of one variable the
    ;; first counts, and full includes the other
    ("docker-socket-full" . "CLAUDE_AIRLOCK_DOCKER_SOCKET=full")
    ("docker-socket" . "CLAUDE_AIRLOCK_DOCKER_SOCKET=1")
    ("writable-config" . "CLAUDE_AIRLOCK_RW_CONFIG=1")
    ("shared-history" . "CLAUDE_AIRLOCK_SHARED_HISTORY=1")
    ;; Claude Code asks before it uses a tool, as outside the sandbox
    ("ask" . "CLAUDE_AIRLOCK_ASK=1")
    ;; Claude Code's own UI in place of line mode, where /login works
    ("native-ui" . "CLAUDE_AIRLOCK_LINE_MODE=0")
    ;; Not in tmux, against `sw-claude-tmux'
    ("no-tmux" . no-tmux)
    ("injection-stop" . "CLAUDE_AIRLOCK_INJECTION_STOP=1")
    ("telemetry" . "CLAUDE_AIRLOCK_TELEMETRY=1")
    ("api-log" . "CLAUDE_AIRLOCK_API_LOG=1")
    ("no-net-log" . "CLAUDE_AIRLOCK_NET_LOG=0")
    ("no-proc-log" . "CLAUDE_AIRLOCK_PROC_LOG=0")
    ("no-cache" . "CLAUDE_AIRLOCK_CACHE=0"))
  "What `sw-claude-with-options' offers for one session.
Each name comes with the settings of the launcher it stands for, one
or a list of them, or with a symbol for what is asked for next.")

(defconst sw-claude-models '("opus" "sonnet" "haiku" "fable")
  "Model aliases offered by `sw-claude-with-options', any other is taken.")

(defconst sw-claude-efforts '("low" "medium" "high" "xhigh" "max")
  "Effort levels offered by `sw-claude-with-options'.")

(defun sw-claude--read-dirs (prompt)
  "Read directories with PROMPT until none is added, colon separated."
  (let ((dirs (list (read-directory-name prompt))))
    (while (y-or-n-p "Add another directory? ")
      (push (read-directory-name prompt) dirs))
    (mapconcat (lambda (dir)
                 (directory-file-name (expand-file-name dir)))
               (nreverse dirs) ":")))

;;; Sessions in a worktree

(defun sw-claude--read-worktree ()
  "Read the name of a worktree for a session, empty for one Claude names."
  (string-trim (read-string "Worktree name (empty for any): ")))

(defun sw-claude--worktree-switches (name)
  "Return the switches of the launcher for a session in worktree NAME.
An empty NAME leaves the name of the worktree to Claude Code."
  (if (string-empty-p name)
      '("--worktree")
    (list "--worktree" name)))

(defun sw-claude--start-in-worktree (name &optional tmux)
  "Start a Claude session of this project in worktree NAME.
Named after NAME, unless a session of the project has that name
already or it takes a : or a *, the name of the session is then read,
as it is for an empty NAME.  TMUX as for `sw-claude--start'."
  (let* ((dir (sw-claude--project-dir))
         (taken (mapcar #'sw-claude--instance-name
                        (sw-claude--buffers-in dir)))
         (instance (unless (or (string-empty-p name)
                               (string-match-p "[:*]" name)
                               (member name taken))
                     name)))
    ;; Never "default", which reads as the session of the checkout here
    (sw-claude--start dir
                      :switches (sw-claude--worktree-switches name)
                      :instance instance
                      :ask-instance (null instance)
                      :tmux tmux)))

(defconst sw-claude--options-done "- start -"
  "The choice of `sw-claude--read-options' that ends the reading.
Always first of the list, so that RET on an empty input picks it in
completion UIs that select the first candidate, as vertico does, where
it would pick the first option instead.")

(defun sw-claude--read-options (&optional exclude)
  "Read names of `sw-claude-session-options', none of EXCLUDE.
One at a time, those chosen already in the prompt and no longer
offered, until `sw-claude--options-done' or an empty input, which
right away is for no option.  The options keep the order they are
defined in, with `sw-claude--options-done' on top, never sorted by
history or name."
  (cl-loop
   with offered = (seq-difference (mapcar #'car sw-claude-session-options)
                                  exclude)
   for option = (completing-read
                 (if chosen
                     (format "Session options (%s): "
                             (string-join chosen ", "))
                   "Session options: ")
                 (sw-completion-table-in-order
                  (cons sw-claude--options-done
                        (seq-difference offered chosen)))
                 nil t)
   until (member option (list "" sw-claude--options-done))
   collect option into chosen
   finally return chosen))

(defun sw-claude--start-with-options (options &optional worktree)
  "Start Claude in the project of this buffer with OPTIONS.
OPTIONS are names of `sw-claude-session-options'.  WORKTREE, the name
of a worktree read already, puts the session in it, as the worktree
option does once it read the name."
  (let ((tmux sw-claude-tmux) env)
    (dolist (option sw-claude-session-options)
      (when (member (car option) options)
        (pcase (cdr option)
          ('no-tmux (setq tmux nil))
          ('dirs
           (push (concat "CLAUDE_AIRLOCK_EXTRA_DIRS="
                         (sw-claude--read-dirs "Extra directory: "))
                 env))
          ('dirs-ro
           (push (concat "CLAUDE_AIRLOCK_EXTRA_DIRS_RO="
                         (sw-claude--read-dirs "Read-only directory: "))
                 env))
          ('worktree
           (unless worktree
             (setq worktree (sw-claude--read-worktree))))
          ;; Empty leaves the choice to Claude Code
          ('model
           (push (concat "CLAUDE_AIRLOCK_MODEL="
                         (completing-read
                          "Model (empty for Claude Code's own): "
                          sw-claude-models))
                 env))
          ('effort
           (push (concat "CLAUDE_AIRLOCK_EFFORT="
                         (completing-read
                          "Effort (empty for Claude Code's own): "
                          sw-claude-efforts nil t))
                 env))
          (settings
           (dolist (setting (ensure-list settings))
             (push setting env))))))
    ;; The setting of tmux `sw-claude--start' gives comes ahead of these
    (let ((process-environment
           (append (nreverse env) process-environment)))
      (if worktree
          (sw-claude--start-in-worktree worktree tmux)
        (sw-claude--start (sw-claude--project-dir) :tmux tmux)))))

(defun sw-claude-with-options (options)
  "Start Claude with OPTIONS, names of `sw-claude-session-options'.
They hold for this one session: directories mounted next to the
project, a git worktree of its own, the model and effort it starts
on, how Claude Code runs, and the doors of the sandbox that are
closed unless asked for.  What every session should get belongs in
~/.config/claude-airlock/config instead."
  (interactive (list (sw-claude--read-options)))
  (sw-claude--start-with-options options))

(defun sw-claude-worktree (name &optional options)
  "Start a Claude session of this project in a git worktree of its own.
Claude Code makes the worktree, NAME, on a branch of its own, so that
the work stays off the branch checked out here.  The session is named
after NAME, see `sw-claude--start-in-worktree'.  An empty NAME leaves
the name of the worktree to Claude Code.  OPTIONS, names of
`sw-claude-session-options', are read next, none for no option, as
`sw-claude-with-options' takes them."
  (interactive (list (sw-claude--read-worktree)
                     (sw-claude--read-options '("worktree"))))
  (sw-claude--start-with-options options name))

;;; Sessions in tmux without a buffer

(defun sw-claude--attach-instance (session)
  "Return the instance name to attach SESSION under.
That of the buffer it started in, as long as no running buffer of its
project has it, else its name in tmux, numbered when that is taken."
  (let* ((name (sw-claude--tmux-session-name session))
         (started (sw-claude--tmux-session-buffer-name session))
         (running (seq-filter #'get-buffer-process
                              (sw-claude--buffers-in
                               (sw-claude--tmux-session-project session))))
         (taken (mapcar #'sw-claude--instance-name running)))
    (or (seq-find (lambda (instance)
                    (and instance (not (member instance taken))))
                  (list (and started (sw-claude--instance-of started))
                        name))
        (cl-loop for number from 2
                 for instance = (format "%s-%d" name number)
                 unless (member instance taken) return instance))))

(defun sw-claude--attach (session &optional display)
  "Attach SESSION, a session in tmux, in a new Claude buffer of its project.
Return that buffer, shown and selected when DISPLAY is non-nil.  It
runs `claude-airlock --attach', and is a session buffer as any:
killing it ends the session, `sw-claude-detach' leaves it running."
  (sw-claude--start (sw-claude--tmux-session-project session)
                    ;; --attach takes the name of the session alone
                    :switches (list "--attach"
                                    (sw-claude--tmux-session-name session))
                    :instance (sw-claude--attach-instance session)
                    :tmux t
                    :display display))

(defun sw-claude--choose (prompt choices &optional always-ask)
  "Return the value of one of CHOICES, (LABEL . VALUE) pairs, read with PROMPT.
The only one without asking unless ALWAYS-ASK is non-nil, nil when
there are none.  Offered in their order."
  (if (and choices (or always-ask (cdr choices)))
      (cdr (assoc (completing-read prompt
                                   (sw-completion-table-in-order choices)
                                   nil t)
                  choices))
    (cdar choices)))

(defun sw-claude--choices (buffers sessions &optional short)
  "Return BUFFERS and SESSIONS as choices of `sw-claude--choose'.
Claude buffers, then sessions in tmux that no buffer shows, each said
to be in tmux or not.  SHORT for a choice within one project."
  (append (mapcar (lambda (buffer)
                    (cons (sw-claude--buffer-label buffer short) buffer))
                  buffers)
          (mapcar (lambda (session)
                    (cons (sw-claude--tmux-session-label session short)
                          session))
                  sessions)))

(defun sw-claude--chosen-buffer (choice &optional display)
  "Return the buffer of CHOICE, a buffer or a session in tmux to attach.
DISPLAY non-nil shows and selects the buffer of a session attached."
  (if (sw-claude--tmux-session-p choice)
      (sw-claude--attach choice display)
    choice))

(defun sw-claude-select-session ()
  "Switch to a Claude session of any project.
Its buffer, or a new one attached to a session in tmux that no buffer
here shows: one detached from, or started elsewhere.  Each is said to
be in tmux or not."
  (interactive)
  (if-let* ((choice (sw-claude--choose
                     "Claude session: "
                     (sw-claude--choices (sw-claude--all-buffers)
                                         (sw-claude--detached-sessions)))))
      (pop-to-buffer (sw-claude--chosen-buffer choice t))
    (sw-claude--not-running)))

(defun sw-claude-attach ()
  "Attach a Claude session in tmux that no buffer here shows.
Those of the current project come first."
  (interactive)
  (let* ((dir (sw-claude--project-dir))
         (sessions (sw-claude--detached-sessions))
         (here-p (lambda (session)
                   (file-equal-p (sw-claude--tmux-session-project session)
                                 dir)))
         (choice (sw-claude--choose
                  "Attach session: "
                  (sw-claude--choices nil
                                      (append (seq-filter here-p sessions)
                                              (seq-remove here-p sessions))))))
    (if choice
        (sw-claude--attach choice t)
      (message "No session in tmux without a buffer"))))

(defun sw-claude-detach (buffer)
  "Detach BUFFER from the session it shows in tmux, which goes on.
`sw-claude-select-session' attaches it again, as `claude-airlock
--attach' does from another terminal.  Interactively the current
buffer, or one of the Claude buffers in tmux."
  (interactive
   (list (if (sw-claude--tmux-socket-of (current-buffer))
             (current-buffer)
           (sw-claude--choose
            "Detach: "
            (mapcar (lambda (buffer) (cons (buffer-name buffer) buffer))
                    (seq-filter (lambda (buffer)
                                  (sw-claude--tmux-socket-of buffer))
                                (buffer-list)))))))
  (let* ((socket (and (buffer-live-p buffer)
                      (sw-claude--tmux-socket-of buffer)))
         (tty (and socket (process-tty-name (get-buffer-process buffer)))))
    (unless tty
      (user-error "No Claude buffer shows a session in tmux"))
    (sw-claude--tmux socket "detach-client" "-t" tty)))

;;; The sandbox menu

(transient-define-prefix sw-claude-airlock-menu ()
  "The Claude sandbox: its sessions, its image and its egress filter."
  [["Sessions"
    ("o" "Start with options" sw-claude-with-options)
    ("w" "Start in a worktree" sw-claude-worktree)
    ("A" "Attach a session in tmux" sw-claude-attach)
    ("D" "Detach from tmux" sw-claude-detach)
    ("s" "Shell in the sandbox" sw-claude-shell)
    ("t" "Trace" sw-claude-trace-menu)
    ("f" "Follow live" sw-claude-trace-follow)]
   ["Image"
    ("u" "Refresh the pins" sw-claude-upgrade-sandbox)
    ("r" "Rebuild" sw-claude-rebuild-sandbox)
    ("p" "Prune old images" sw-claude-prune-sandbox)
    ("d" "Show the Dockerfile" sw-claude-dockerfile)]
   ["Egress filter"
    ("n" "Refused domains" sw-claude-net-log)
    ("a" "Edit the allowlist" sw-claude-edit-allowed-domains)
    ("R" "Reload" sw-claude-net-reload)]])

(provide 'sw-claude)
;;; sw-claude.el ends here
