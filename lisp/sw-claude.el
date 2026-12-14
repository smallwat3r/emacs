;;; sw-claude.el --- Claude Code integration -*- lexical-binding: t -*-

;;; Commentary:
;; Claude Code sessions for AI-assisted coding, each in an eat buffer.
;; Claude runs inside a Docker sandbox via the claude-airlock launcher
;; (from the claude-airlock repository), which mounts the project
;; directory, shares the login and the git config, and keeps a record
;; of what each session did.  On top of the sessions themselves, and
;; sending them regions, files and commands, this covers the launcher's
;; own features: opening doors for one session (egress filter, SSH
;; agent, Docker socket), a shell in the sandbox, the trace of a
;; session and following one live, the upkeep of the image, ending a
;; session so that the launcher's checks run, and the sessions that run
;; in tmux, reached from elsewhere too.

;;; Code:

(require 'sw-lib)
(require 'sw-terminal)
(require 'cl-lib)
(require 'seq)
(require 'project)
(require 'ansi-color)
(require 'transient)

(defcustom sw-claude-airlock-script
  (or (executable-find "claude-airlock")
      (expand-file-name "~/code/claude-airlock/bin/claude-airlock"))
  "Path to the Docker wrapper script for sandboxed Claude.
It lives in the claude-airlock repository, found on `exec-path'
or at its usual checkout."
  :type 'file
  :group 'tools)

(defcustom sw-claude-tmux-program "tmux"
  "The tmux the sessions of `sw-claude-tmux' are reached with."
  :type 'string
  :group 'tools)

(defcustom sw-claude-tmux (and (executable-find sw-claude-tmux-program) t)
  "Non-nil runs each Claude session in a tmux of its own on the host.
`claude-airlock --attach' then reaches it from another terminal, and
`sw-claude-select-session' lists it once no buffer shows it.  The
sandbox shell and `sw-claude-ephemeral' runs never use it."
  :type 'boolean
  :group 'tools)

(defun sw-claude-notify (title message)
  "Display a notification with TITLE and MESSAGE.
Uses notify-send on Linux, osascript on macOS, without waiting for them.
The texts reach osascript as arguments, never as script source."
  (cond
   ((and sw-is-linux (executable-find "notify-send"))
    (call-process "notify-send" nil 0 nil title message))
   (sw-is-mac
    (call-process "osascript" nil 0 nil
                  "-e" "on run argv"
                  "-e" "display notification (item 2 of argv) with title (item 1 of argv)"
                  "-e" "end run"
                  title message))))

(defun sw-claude-display-buffer-full-frame (buffer)
  "Display BUFFER, that of a Claude session, return its window.
If only one window exists, use full frame.
If in a split view, display in the current window."
  (display-buffer buffer
                  (if (one-window-p)
                      '((display-buffer-full-frame))
                    '((display-buffer-same-window)))))

;;; The launcher

(defun sw-claude--sandbox-root ()
  "Return the claude-airlock checkout the launcher belongs to."
  (file-name-directory
   (directory-file-name
    (file-name-directory (file-truename sw-claude-airlock-script)))))

(defun sw-claude--project-dir ()
  "Return the directory a session of the current buffer runs in."
  (expand-file-name
   (or (locate-dominating-file default-directory ".git")
       default-directory)))

(defun sw-claude--launcher-compile (&rest args)
  "Run the launcher with ARGS in a compilation buffer."
  (compile (mapconcat #'shell-quote-argument
                      (cons sw-claude-airlock-script args) " ")))

(defvar-local sw-claude--output-args nil
  "Launcher arguments that produced the output of this buffer.")

(defvar-local sw-claude--output-follow nil
  "Non-nil when this buffer follows output that keeps coming.")

(defun sw-claude--output-revert (&rest _)
  "Run the launcher command of the current buffer again."
  (sw-claude--launcher-buffer (buffer-name)
                              sw-claude--output-args
                              sw-claude--output-follow))

(define-derived-mode sw-claude-output-mode special-mode "Claude-Sandbox"
  "Major mode for the output of the claude-airlock launcher.
\\[revert-buffer] runs the command again, \\[quit-window] leaves.
Copies come without line mode's gutter."
  (setq truncate-lines t)
  (add-function :around (local 'filter-buffer-substring-function)
                #'sw-claude--filter-output-copy)
  (setq-local ansi-color-context-region nil)
  (setq-local revert-buffer-function #'sw-claude--output-revert))

(defun sw-claude--output-filter (proc string)
  "Append STRING, the output of PROC, to its buffer with its colours.
A window that sits at the end of a followed buffer stays there."
  (let ((buffer (process-buffer proc)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((inhibit-read-only t)
               (start (point-max))
               (following
                (and sw-claude--output-follow
                     (seq-filter (lambda (win) (= (window-point win) start))
                                 (get-buffer-window-list buffer nil t)))))
          (save-excursion
            (goto-char start)
            (insert string)
            (ansi-color-apply-on-region start (point-max)))
          (dolist (win following)
            (set-window-point win (point-max))))))))

(defun sw-claude--launcher-buffer (name args &optional follow)
  "Run the launcher with ARGS for the current project, output in buffer NAME.
The output is not a terminal's, so the launcher writes plain lines
that each say when, who and what, without its pager.  FOLLOW
non-nil is for output that keeps coming: windows at the end of the
buffer scroll along."
  (let ((dir (sw-claude--project-dir))
        (buffer (get-buffer-create name))
        ;; Colours although the output is a pipe, and no buffering on
        ;; the way, a followed session shows as it happens
        (process-environment
         (append '("FORCE_COLOR=1" "PYTHONUNBUFFERED=1")
                 process-environment)))
    (when-let* ((running (get-buffer-process buffer)))
      (delete-process running))
    (with-current-buffer buffer
      (sw-claude-output-mode)
      (let ((inhibit-read-only t))
        (erase-buffer))
      (setq default-directory dir
            sw-claude--output-args args
            sw-claude--output-follow follow)
      (make-process
       :name "claude-airlock"
       :buffer buffer
       :command (cons sw-claude-airlock-script args)
       :connection-type 'pipe
       :noquery t
       :filter #'sw-claude--output-filter
       :sentinel #'ignore))
    (pop-to-buffer buffer)))

;;; The image and the egress filter

(defun sw-claude-upgrade-sandbox ()
  "Refresh the pinned versions of the Claude Docker sandbox image.
Run `sw-claude-rebuild-sandbox' afterwards to build the new image."
  (interactive)
  (compile (shell-quote-argument
            (expand-file-name "docker/update-pins.py"
                              (sw-claude--sandbox-root)))))

(defun sw-claude-rebuild-sandbox ()
  "Force rebuild the Claude Docker sandbox image."
  (interactive)
  (sw-claude--launcher-compile "--rebuild"))

(defun sw-claude-prune-sandbox ()
  "Delete every Claude Docker sandbox image but the current one."
  (interactive)
  (when (y-or-n-p "Delete all sandbox images but the current one? ")
    (sw-claude--launcher-compile "--prune")))

(defun sw-claude-dockerfile ()
  "Show the Dockerfile the sandbox image is built from."
  (interactive)
  (sw-claude--launcher-buffer "*claude-dockerfile*" '("--dockerfile")))

(defun sw-claude-net-log ()
  "Show the domains the egress filter refused, most frequent first."
  (interactive)
  (sw-claude--launcher-buffer "*claude-net-log*" '("--net-log")))

(defun sw-claude-net-reload ()
  "Restart the egress filter, so that it reads its allowlist again.
The connections of the filtered sessions drop for a moment."
  (interactive)
  (sw-run-async (list sw-claude-airlock-script "--net-reload")))

(defun sw-claude-edit-allowed-domains ()
  "Visit the allowlist of the egress filter.
`sw-claude-net-reload' applies it to the sessions that run."
  (interactive)
  (find-file (expand-file-name "docker/allowed-domains.txt"
                               (sw-claude--sandbox-root))))

;;; Reviewing a session

(defun sw-claude--read-session ()
  "Read a session of the current project, return the start of its id."
  (let* ((default-directory (sw-claude--project-dir))
         (sessions
          (condition-case nil
              (process-lines sw-claude-airlock-script "--trace" "list")
            (error (user-error "No session recorded for %s"
                               default-directory))))
         ;; The launcher lists the latest first, keep its order
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action sessions string pred))))
         (choice (completing-read "Session: " table nil t)))
    ;; A line is when (16 columns), the start of the id, then the rest
    (if (string-match "\\`.\\{16\\}  \\([^ ]+\\)" choice)
        (match-string 1 choice)
      (user-error "No session id in: %s" choice))))

(defun sw-claude-trace (&optional args)
  "Show what the latest Claude session of this project did.
ARGS are the options of `sw-claude-trace-menu'."
  (interactive (list (transient-args 'sw-claude-trace-menu)))
  (sw-claude--launcher-buffer "*claude-trace*" (cons "--trace" args)))

(defun sw-claude-trace-session (session &optional args)
  "Show what SESSION, a Claude session of this project, did.
SESSION is the start of its id.  ARGS are the options of
`sw-claude-trace-menu'."
  (interactive (list (sw-claude--read-session)
                     (transient-args 'sw-claude-trace-menu)))
  (sw-claude--launcher-buffer "*claude-trace*"
                              (append (list "--trace" session) args)))

(defun sw-claude-trace-follow (&optional args)
  "Show what the Claude sessions of this project do, as they do it.
Needs nothing from the sessions, so it can start before them and
stop at any time: kill the buffer.  ARGS are the options of
`sw-claude-trace-menu'."
  (interactive (list (transient-args 'sw-claude-trace-menu)))
  (sw-claude--launcher-buffer "*claude-follow*"
                              (append '("--trace" "--follow") args)
                              t))

(transient-define-prefix sw-claude-trace-menu ()
  "Review what the sandboxed Claude sessions of this project did."
  :incompatible '(("--verbose" "--json"))
  ["Show"
   ("-v" "Commands, diffs and output whole" "--verbose")
   ("-j" "As JSON Lines" "--json")
   ("-f" "Only what went wrong" "--failed")
   ("-o" "Only these kinds" "--only="
    :prompt "Kinds, comma separated (bash,net,edit,dns...): ")]
  ["Trace"
   ("t" "Latest session" sw-claude-trace)
   ("s" "Pick a session" sw-claude-trace-session)
   ("f" "Follow live" sw-claude-trace-follow)])

;;; Ending a session

;; Killing the buffer of a session, or its process, takes the launcher
;; down with it: the check of what the session left behind and the
;; records of its sidecars are then left to the next launch, and what
;; the launcher has to say goes nowhere.  Told to end with SIGTERM it
;; stops the container and ends as after any session, so that is how
;; a session is ended here, and what it reports is kept.

(defconst sw-claude--report-lines 60
  "How many lines from the end of a session buffer may hold its report.")

(defvar-local sw-claude--ending nil
  "Non-nil once the session of this buffer was told to end.")

(defvar-local sw-claude--kill-on-exit nil
  "Non-nil when this buffer is to be killed once its launcher is done.")

(defun sw-claude--launcher-report ()
  "Return what the launcher said at the end of the current buffer, or nil.
Its lines start with its name in the first column, where the TUI,
which indents what it shows, has nothing."
  (save-excursion
    (goto-char (point-max))
    (forward-line (- sw-claude--report-lines))
    (when (re-search-forward "^claude-airlock: " nil t)
      (let ((text (buffer-substring-no-properties (match-beginning 0)
                                                  (point-max))))
        (string-trim
         (replace-regexp-in-string
          "\nProcess [^\n]*\n?\\'" ""
          (replace-regexp-in-string "\r" "" text)))))))

(defun sw-claude--show-report (session report)
  "Show REPORT, what the launcher said when SESSION ended."
  (let ((buffer (get-buffer-create "*claude-airlock*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'special-mode)
        (special-mode))
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert (format "=== %s | %s\n%s\n\n"
                        (format-time-string "%F %T") session report))))
    (display-buffer buffer)
    (sw-claude-notify "Claude sandbox"
                      (format "%s left something to review" session))))

;;; Session buffers

;; A session runs in a buffer named *claude:DIR:INSTANCE*, DIR its
;; directory and INSTANCE its name among the sessions of DIR.  The
;; launcher gets that name as CLAUDE_BUFFER_NAME, and names the
;; container and the tmux session after the instance in it.

(defconst sw-claude--buffer-regexp
  "\\`\\*claude:\\([^:]+\\)\\(?::\\([^*]+\\)\\)?\\*\\'"
  "What the name of a session buffer is, its directory and its instance.")

(defun sw-claude--session-dir ()
  "Return the directory a Claude session of the current buffer runs in.
The root of its project, else the directory of its file, else
`default-directory'."
  (file-name-as-directory
   (expand-file-name
    (if-let* ((project (project-current)))
        (project-root project)
      (if buffer-file-name
          (file-name-directory buffer-file-name)
        default-directory)))))

(defun sw-claude--buffer-name (dir instance)
  "Return the name of the buffer of INSTANCE, a session in DIR."
  (format "*claude:%s:%s*"
          (file-name-as-directory (abbreviate-file-name (file-truename dir)))
          instance))

(defun sw-claude--buffer-p (buffer)
  "Non-nil when BUFFER, a buffer or its name, is that of a Claude session."
  (when-let* ((name (if (stringp buffer) buffer (buffer-name buffer))))
    (string-match-p sw-claude--buffer-regexp name)))

(defun sw-claude--buffer-dir (buffer)
  "Return the directory of the session of BUFFER, a Claude buffer."
  (let ((name (buffer-name buffer)))
    (when (and name (string-match sw-claude--buffer-regexp name))
      (match-string 1 name))))

(defun sw-claude--instance-of (buffer-name)
  "Return the instance of the session of BUFFER-NAME, nil for none."
  (when (string-match sw-claude--buffer-regexp buffer-name)
    (match-string 2 buffer-name)))

(defun sw-claude--instance-name (buffer)
  "Return the instance of the session of BUFFER, \"default\" for none."
  (or (sw-claude--instance-of (buffer-name buffer)) "default"))

(defun sw-claude--display-name (buffer)
  "Return how BUFFER, a Claude buffer, is named among those of any project."
  (let ((dir (sw-claude--buffer-dir buffer)))
    (format "%s:%s (%s)"
            (file-name-nondirectory (directory-file-name dir))
            (sw-claude--instance-name buffer)
            dir)))

(defun sw-claude--all-buffers ()
  "Return the Claude buffers, of any project."
  (seq-filter #'sw-claude--buffer-p (buffer-list)))

(defun sw-claude--buffers-in (dir)
  "Return the Claude buffers of the sessions in DIR."
  (seq-filter (lambda (buffer)
                (file-equal-p (sw-claude--buffer-dir buffer) dir))
              (sw-claude--all-buffers)))

(defun sw-claude--not-running ()
  "Say that no Claude session runs."
  (message "Claude is not running"))

;;; Sessions in tmux

;; With CLAUDE_AIRLOCK_TMUX=1 the launcher runs its session in a tmux
;; server of its own on the host, whose socket is in the launcher's
;; records, and becomes the client of that server: the process of the
;; buffer is then the tmux client, and killing it only detaches.  So a
;; session in tmux is told to end through the launcher in the tmux
;; window.  Once its session is over that launcher holds the window
;; until Enter is pressed there, with what it said last on it, which is
;; read through tmux, its long lines whole where the window wraps them.
;; Every call of tmux names the socket and reads no config file, as the
;; launcher's own do: what tmux reads can run commands on the host.

(defconst sw-claude--held-regexp
  (concat "^claude-airlock: done\\(?: with status [0-9]+\\)?,"
          " Enter closes this window[ \t]*$")
  "What the launcher says in its tmux window once its session is over.")

(defconst sw-claude--tmux-check-seconds 1
  "Seconds between two looks for the tmux client of a buffer.")

(defvar-local sw-claude--tmux-expected nil
  "Non-nil when the launcher of this buffer runs its session in tmux.")

(defvar-local sw-claude--tmux-socket nil
  "The socket of the tmux server the session of this buffer runs in.")

(defvar-local sw-claude--tmux-timer nil
  "The timer that looks for the tmux client of this buffer.")

(defvar-local sw-claude--window-held nil
  "Non-nil once the session of this buffer is over in its tmux window.")

(cl-defstruct (sw-claude--tmux-session
               (:constructor sw-claude--tmux-session-make)
               (:copier nil))
  "A session that runs in a tmux of the launcher's."
  name socket project attached buffer-name)

(defun sw-claude--tmux-dir ()
  "Return the directory of the sockets of the sessions in tmux.
Where the launcher has it, a relative XDG_STATE_HOME is ignored."
  (let ((state (getenv "XDG_STATE_HOME")))
    (expand-file-name "claude-airlock/tmux"
                      (if (and state (string-prefix-p "/" state))
                          state
                        "~/.local/state"))))

(defun sw-claude--tmux (socket &rest args)
  "Run tmux with ARGS on the server of SOCKET.
Return its output, nil when it fails or tmux is not installed.  With
-u: in a locale that is not UTF-8 tmux writes each control character
it outputs as _, the tabs that separate what it is asked among them."
  (with-temp-buffer
    (condition-case nil
        (when (zerop (apply #'call-process sw-claude-tmux-program nil '(t nil)
                            nil "-u" "-S" socket "-f" null-device args))
          (buffer-string))
      (file-missing nil))))

(defun sw-claude--tmux-socket-in (args)
  "Return the socket of the launcher's tmux in ARGS, a command line.
That of the tmux client the launcher becomes, which names it."
  (let ((dir (sw-claude--tmux-dir)))
    (seq-find (lambda (arg)
                (and (string-match-p "\\`/.*/[A-Za-z0-9_-]+\\'" arg)
                     (file-equal-p (file-name-directory arg) dir)))
              (split-string (or args "") "[ ()]+" t))))

(defun sw-claude--tmux-socket-of (buffer)
  "Return the socket of the tmux server the session of BUFFER runs in.
Nil when it runs in none, or not yet: the launcher becomes the tmux
client once the image is ready.  Kept once found, it is needed once
the client is gone, see `sw-claude--look-for-tmux'."
  (with-current-buffer buffer
    (or sw-claude--tmux-socket
        (let ((proc (get-buffer-process buffer)))
          (when (and sw-claude--tmux-expected (process-live-p proc))
            (setq sw-claude--tmux-socket
                  (sw-claude--tmux-socket-in
                   (alist-get 'args
                              (process-attributes (process-id proc))))))))))

(defun sw-claude--look-for-tmux (buffer)
  "Look for the tmux client of BUFFER until it is found.
Every `sw-claude--tmux-check-seconds', for as long as its launcher
runs: a session can be quiet, and its client is needed to tell a
detach from an end once it is gone."
  (with-current-buffer buffer
    (setq sw-claude--tmux-timer
          (run-with-timer
           sw-claude--tmux-check-seconds sw-claude--tmux-check-seconds
           (lambda ()
             (unless (and (buffer-live-p buffer)
                          (process-live-p (get-buffer-process buffer))
                          (not (sw-claude--tmux-socket-of buffer)))
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (cancel-timer sw-claude--tmux-timer)
                   (setq sw-claude--tmux-timer nil)))))))
    (add-hook 'kill-buffer-hook
              (lambda ()
                (when sw-claude--tmux-timer
                  (cancel-timer sw-claude--tmux-timer)))
              nil t)))

(defun sw-claude--tmux-session-target (socket)
  "Return the tmux target of the one session on the server of SOCKET.
The server is named after its session, which takes no other name."
  (concat "=" (file-name-nondirectory socket)))

(defun sw-claude--tmux-pane (socket)
  "Return (ID . PID) of the pane the launcher runs in, on SOCKET's server."
  (when-let* ((target (sw-claude--tmux-session-target socket))
              (said (sw-claude--tmux socket "list-panes" "-s" "-t" target
                                     "-F" "#{pane_id} #{pane_pid}"))
              ((string-match "\\`\\(%[0-9]+\\) \\([0-9]+\\)$" said)))
    (cons (match-string 1 said) (string-to-number (match-string 2 said)))))

(defun sw-claude--tmux-alive-p (socket)
  "Non-nil when the session of SOCKET still runs."
  (sw-claude--tmux socket "has-session"
                   "-t" (sw-claude--tmux-session-target socket)))

(defun sw-claude--held-p ()
  "Non-nil when the current buffer ends on the launcher holding its window."
  (save-excursion
    (goto-char (point-max))
    (skip-chars-backward " \t\n")
    (forward-line 0)
    (looking-at-p sw-claude--held-regexp)))

(defun sw-claude--held-report (text)
  "Return what the launcher said at the end of TEXT, its tmux window.
Without its line that says Enter closes the window, nil when it said
nothing else."
  (with-temp-buffer
    (insert text)
    (delete-trailing-whitespace)
    (goto-char (point-max))
    (when (re-search-backward sw-claude--held-regexp nil t)
      (delete-region (point) (point-max)))
    (let ((report (sw-claude--launcher-report)))
      (unless (string-empty-p (or report ""))
        report))))

(defun sw-claude--window-held (buffer)
  "Take what the launcher of BUFFER said as its session ended in tmux.
Its window waits for Enter.  A session that was told to end from here
is then done with: its tmux server is ended, which closes the window
and BUFFER with it."
  (with-current-buffer buffer
    (setq sw-claude--window-held t)
    (let* ((socket (sw-claude--tmux-socket-of buffer))
           (pane (and socket (sw-claude--tmux-pane socket)))
           (text (or (and pane
                          (sw-claude--tmux
                           socket "capture-pane" "-p" "-J"
                           "-S" (format "-%d" sw-claude--report-lines)
                           "-t" (car pane)))
                     (buffer-substring-no-properties (point-min) (point-max))))
           (report (sw-claude--held-report text)))
      (cond (report (sw-claude--show-report (buffer-name) report))
            (sw-claude--ending
             (message "%s ended, the sandbox has nothing to report"
                      (buffer-name))))
      (when (and sw-claude--ending socket)
        (sw-claude--tmux socket "kill-server")))))

(defun sw-claude--watch-output (buffer)
  "Notice when the session of BUFFER is over in its tmux window.
For `eat--process-output-queue', after it wrote to BUFFER."
  (when (and (buffer-live-p buffer)
             (buffer-local-value 'sw-claude--tmux-expected buffer)
             (not (buffer-local-value 'sw-claude--window-held buffer)))
    (with-current-buffer buffer
      (when (sw-claude--held-p)
        (sw-claude--window-held buffer)))))

(with-eval-after-load 'eat
  (advice-add 'eat--process-output-queue :after #'sw-claude--watch-output))

(defun sw-claude--tmux-session-at (socket)
  "Return the session that runs on the server of SOCKET, nil for none."
  (let ((attributes (file-attributes socket))
        (name (file-name-nondirectory socket)))
    (when-let* (((and attributes
                      (string-prefix-p "s" (file-attribute-modes attributes))))
                (said (sw-claude--tmux
                       socket "list-sessions" "-F"
                       "#{session_name}\t#{session_attached}\t#{session_path}"))
                (fields (seq-find (lambda (fields)
                                    (equal (car fields) name))
                                  (mapcar (lambda (line)
                                            (split-string line "\t"))
                                          (split-string said "\n" t))))
                ((>= (length fields) 3)))
      (sw-claude--tmux-session-make
       :name name
       :socket socket
       :attached (string-to-number (nth 1 fields))
       ;; The path is the last field, a tab in it is its own
       :project (string-join (nthcdr 2 fields) "\t")
       :buffer-name (sw-claude--tmux-started-in socket)))))

(defun sw-claude--tmux-started-in (socket)
  "Return the name of the Emacs buffer the session of SOCKET started in.
The server has the environment of the launcher that started it, nil
for a session started elsewhere."
  (when-let* ((said (sw-claude--tmux socket "show-environment" "-g"
                                     "CLAUDE_BUFFER_NAME"))
              ((string-match "\\`CLAUDE_BUFFER_NAME=\\(.+\\)" said)))
    (match-string 1 said)))

(defun sw-claude--tmux-sessions ()
  "Return the sessions that run in tmux, of any project."
  (let ((dir (sw-claude--tmux-dir)))
    (when (and (file-directory-p dir)
               (executable-find sw-claude-tmux-program))
      (delq nil (mapcar #'sw-claude--tmux-session-at
                        (directory-files dir t "\\`[A-Za-z0-9_-]+\\'"))))))

(defun sw-claude--detached-sessions (&optional dir)
  "Return the sessions in tmux that no buffer here shows.
Those of the project in DIR alone when DIR is non-nil."
  (let ((here (delq nil
                    (mapcar (lambda (buffer)
                              (when-let* ((socket
                                           (sw-claude--tmux-socket-of buffer)))
                                (file-name-nondirectory socket)))
                            (buffer-list)))))
    (seq-filter (lambda (session)
                  (and (not (member (sw-claude--tmux-session-name session)
                                    here))
                       (or (null dir)
                           (file-equal-p
                            (sw-claude--tmux-session-project session) dir))))
                (sw-claude--tmux-sessions))))

(defun sw-claude--tmux-session-label (session &optional short)
  "Return how SESSION, a session in tmux with no buffer here, is offered.
SHORT leaves its project out, for a choice within that project."
  (format "%s%s [tmux, %s]"
          (sw-claude--tmux-session-name session)
          (if short
              ""
            (format " (%s)" (abbreviate-file-name
                             (sw-claude--tmux-session-project session))))
          (if (> (sw-claude--tmux-session-attached session) 0)
              "attached elsewhere"
            "detached")))

(defun sw-claude--buffer-label (buffer &optional short)
  "Return how BUFFER, a Claude buffer, is offered: whether it is in tmux.
SHORT names its instance alone, for a choice within its project."
  (format "%s [%s]"
          (if short
              (sw-claude--instance-name buffer)
            (sw-claude--display-name buffer))
          (if (or (sw-claude--tmux-socket-of buffer)
                  (buffer-local-value 'sw-claude--tmux-expected buffer))
              "tmux"
            "no tmux")))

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

(defvar eat-terminal)
(defvar eat-kill-buffer-on-exit)
(defvar eat-enable-mouse)
(defvar eat-enable-alternative-display)
(defvar eat-enable-directory-tracking)
(defvar eat-enable-shell-command-history)
(defvar eat--semi-char-mode)
(defvar eat--synchronize-scroll-function)
(declare-function eat-make "eat"
                  (name program &optional startfile &rest switches))
(declare-function eat--adjust-process-window-size "eat" (process windows))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-set-parameter "eat" (terminal parameter value))
(declare-function eat-term-send-string-as-yank "eat" (terminal args))

(defconst sw-claude-large-buffer-threshold 100000
  "Characters of a buffer that `sw-claude-send-region' sends without asking.")

(defvar sw-claude--command-history nil
  "What was sent to Claude sessions with `sw-claude-send-command'.")

(defvar sw-claude--elsewhere (make-hash-table :test #'equal)
  "The Claude buffer of another project picked for a directory with none.")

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

(defun sw-claude--bell (_terminal)
  "Say that a Claude session waits for its user.
For the `ring-bell-function' of its terminal, Claude Code rings it."
  (sw-claude-notify "Claude ready" "Waiting for your response"))

(defun sw-claude--synchronize-scroll (windows)
  "Keep the cursor of a Claude session in view in WINDOWS.
For `eat--synchronize-scroll-function'.  The prompt stays at the bottom
of the window, and a cursor out of view is centred, instead of eat's
jump to the start of the terminal.  WINDOWS may hold `buffer', for the
point of the current buffer.  Nothing moves while the terminal is not
in semi-char mode, read as it is in evil's normal state."
  (dolist (window windows)
    (if (eq window 'buffer)
        (goto-char (eat-term-display-cursor eat-terminal))
      (when eat--semi-char-mode
        (let ((cursor (eat-term-display-cursor eat-terminal)))
          (set-window-point window cursor)
          (cond ((>= cursor (- (point-max) 2))
                 (with-selected-window window
                   (goto-char cursor)
                   (recenter -1)))
                ((not (pos-visible-in-window-p cursor window))
                 (with-selected-window window
                   (goto-char cursor)
                   (recenter)))))))))

(defun sw-claude--adjust-window-size (process windows)
  "Resize the terminal of PROCESS, a Claude session, when its width changes.
For the `adjust-window-size-function' of PROCESS, in place of eat's,
which WINDOWS, those that show its buffer, are passed on to.  A change
of height alone, a minibuffer that grows over the window or a window
split off below it, is left out: the TUI, or tmux, would redraw for
it, and leave copies of the screen in the scrollback.  The terminal
keeps its height then, its window shows its last rows, or more of
what scrolled off."
  (when-let* ((size (funcall window-adjust-process-window-size-function
                             process windows))
              ((not (eql (car size) (process-get process 'sw-claude-width)))))
    (process-put process 'sw-claude-width (car size))
    (eat--adjust-process-window-size process windows)))

(defun sw-claude-send-escape ()
  "Send Escape to the Claude session of this buffer."
  (interactive)
  (sw-eat--send "\e"))

(defun sw-claude-send-newline ()
  "Go on to a new line of the prompt of the Claude session of this buffer."
  (interactive)
  (sw-eat--send "\e\C-m"))

(defun sw-claude-send-return ()
  "Send the prompt of the Claude session of this buffer."
  (interactive)
  (sw-eat--send "\r"))

(defvar sw-claude-session-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-g") #'sw-claude-send-escape)
    (define-key map (kbd "<S-return>") #'sw-claude-send-newline)
    (define-key map (kbd "<return>") #'sw-claude-send-return)
    map)
  "Keys of a Claude session buffer, over those of eat.")

(defun sw-claude--setup-session (tmux)
  "Set up the current buffer, that of a Claude session just started.
Its copies come without line mode's gutter or the TUI's padding, see
`sw-claude--filter-session-copy', the mouse wheel scrolls the window,
which eat would otherwise forward to the TUI once Claude tracks the
mouse, and what scrolls off is kept when the session runs in tmux,
which draws on the alternate screen where eat keeps no scrollback.
Its terminal is resized for a change of width alone, its bell
notifies, and its launcher is watched, TMUX non-nil when it runs the
session in tmux."
  (add-function :around (local 'filter-buffer-substring-function)
                #'sw-claude--filter-session-copy)
  (setq-local eat-enable-mouse nil
              ;; Paths in the sandbox are no directory of the host's
              eat-enable-directory-tracking nil
              eat-enable-shell-command-history nil
              eat--synchronize-scroll-function #'sw-claude--synchronize-scroll)
  ;; Obsolete since eat 0.9, without a replacement, and still read
  ;; each time a program asks for the alternate screen
  (with-suppressed-warnings ((obsolete eat-enable-alternative-display))
    (setq-local eat-enable-alternative-display nil))
  (when-let* ((process (get-buffer-process (current-buffer))))
    (process-put process 'adjust-window-size-function
                 #'sw-claude--adjust-window-size))
  (when (bound-and-true-p eat-terminal)
    (eat-term-set-parameter eat-terminal 'ring-bell-function
                            #'sw-claude--bell))
  (face-remap-add-relative 'nobreak-space :underline nil)
  (unless (eq (current-local-map) sw-claude-session-map)
    (set-keymap-parent sw-claude-session-map (current-local-map))
    (use-local-map sw-claude-session-map))
  (sw-claude--watch-session tmux))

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
        (sw-claude--setup-session tmux))
      buffer)))

(defun sw-claude ()
  "Start a Claude session in the project of this buffer.
Named when the project has one already."
  (interactive)
  (sw-claude--start (sw-claude--session-dir)))

(defun sw-claude-in-directory (dir)
  "Start a Claude session in DIR."
  (interactive "DStart Claude in: ")
  (sw-claude--start dir))

(defun sw-claude-new-instance ()
  "Start a Claude session in the project of this buffer, named first."
  (interactive)
  (sw-claude--start (sw-claude--session-dir) :ask-instance t))

(defun sw-claude-continue ()
  "Start a Claude session that goes on with the last of this project."
  (interactive)
  (sw-claude--start (sw-claude--session-dir) :switches '("--continue")))

(defun sw-claude-resume ()
  "Start a Claude session that resumes one of this project, picked in it."
  (interactive)
  (sw-claude--start (sw-claude--session-dir) :switches '("--resume")))

(defun sw-claude--session-buffer ()
  "Return the buffer of the Claude session the current buffer works with.
That of its project, picked when it has several: its Claude buffers
and its sessions in tmux that no buffer shows are offered together,
each said to be in tmux or not, and one in tmux that is picked is
attached in a new buffer.  So is the one session of the project when
it has no buffer.  A project with none works with a session of
another, picked once, then remembered for as long as it runs.  Nil
when none runs."
  (let* ((dir (sw-claude--session-dir))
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

(defun sw-claude--file-reference (file &optional lines)
  "Return the @ reference of FILE, at LINES when non-nil.
The path is the true one on the host, as the sandbox mounts the
project where the host has it, which also holds for a session that
runs in a worktree of the project."
  (concat "@" (file-local-name (file-truename file))
          (and lines (concat ":" lines))))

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
                    (format "%d-%d"
                            (line-number-at-pos (region-beginning) t)
                            (line-number-at-pos (region-end) t))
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
  (let* ((dir (sw-claude--session-dir))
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

(defconst sw-claude--no-option "- none -"
  "The choice of `sw-claude--read-options' that stands for no option.
Always first of the list, so that RET on an empty input picks it in
completion UIs that select the first candidate, as vertico does, where
it would pick the first option instead.")

(defun sw-claude--read-options (&optional exclude)
  "Read names of `sw-claude-session-options', none of EXCLUDE.
Empty, or `sw-claude--no-option', for none.  The options keep the
order they are defined in, with `sw-claude--no-option' on top, never
sorted by history or name."
  (let ((choices (cons sw-claude--no-option
                       (seq-difference
                        (mapcar #'car sw-claude-session-options)
                        exclude))))
    (delete sw-claude--no-option
            (completing-read-multiple
             "Session options (comma separated): "
             (lambda (string pred action)
               (if (eq action 'metadata)
                   '(metadata (display-sort-function . identity)
                              (cycle-sort-function . identity))
                 (complete-with-action action choices string pred)))
             nil t))))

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
        (sw-claude--start (sw-claude--session-dir) :tmux tmux)))))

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
      (let ((table (lambda (string pred action)
                     (if (eq action 'metadata)
                         '(metadata (display-sort-function . identity)
                                    (cycle-sort-function . identity))
                       (complete-with-action action choices string pred)))))
        (cdr (assoc (completing-read prompt table nil t) choices)))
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

;;; Copying from a session

(defconst sw-claude--gutter-regexp "|\\(?: \\|$\\)"
  "What line mode starts each row of the session's word with.
A reply of Claude's, a line the session wrote, a call it asks about:
\"| \", or a lone \"|\" on an empty row, GUTTER of the launcher's
report/layout.py.  No line of the launcher's own starts with it.")

(defun sw-claude--gutter-left (pos)
  "Return how much of line mode's gutter is left on the line of POS.
The characters of it from POS on, 0 when POS is past it, nil when the
line has none."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (when (looking-at sw-claude--gutter-regexp)
      (max 0 (- (match-end 0) pos)))))

(defun sw-claude--strip-gutter (text gutter)
  "Return TEXT, copied from line mode, without the gutter of its rows.
GUTTER is what `sw-claude--gutter-left' says of where the copy
starts: the first line of TEXT loses what is left of the gutter from
there, the others lose all of theirs."
  (let* ((break (or (string-search "\n" text) (length text)))
         (first (substring text (min (or gutter 0) break) break)))
    (concat first
            (replace-regexp-in-string (concat "^" sw-claude--gutter-regexp) ""
                                      (substring text break)))))

(defun sw-claude--prose-line-p (line)
  "Non-nil when LINE looks like flowing prose safe to reflow.
Indented lines (code blocks, diff gutters, wrapped list items) and
lines starting with TUI chrome glyphs keep their line breaks."
  (not (string-match-p "\\`[ \t●⏺⎿│❯✻>+|-]" line)))

(defun sw-claude--clean-copy (text gutter)
  "Clean what Claude's interface adds of copied TEXT.
GUTTER is what `sw-claude--gutter-left' says of where the copy
starts.  Strip the trailing padding, then line mode's gutter from
its rows, or the native TUI's two-space left margin when the copy
holds no row of line mode, then join the prose lines either of them
wrapped, see `sw-claude--reflow'."
  (let ((text (replace-regexp-in-string "[ \t]+$" "" text)))
    (sw-claude--reflow
     (if (or gutter
             (string-match-p (concat "\n" sw-claude--gutter-regexp) text))
         (sw-claude--strip-gutter text gutter)
       (replace-regexp-in-string "^  " "" text)))))

(defun sw-claude--reflow (text)
  "Join the prose lines of copied TEXT that were hard-wrapped.
Line mode and the native TUI both wrap prose to the width of the
terminal with real newlines, so wraps are detected by length: a
prose line ending near the longest line in the copy continues on
the next prose line."
  (let* ((lines (split-string text "\n"))
         (maxlen (apply #'max 0 (mapcar #'length lines))))
    ;; Width heuristic, a long final paragraph line followed by
    ;; text joins wrongly; good enough for prose copies.
    (if (< maxlen 60)
        text
      (let (out)
        (while lines
          (let* ((line (pop lines))
                 (seg line))
            (while (and lines
                        (>= (length seg) (- maxlen 15))
                        (sw-claude--prose-line-p seg)
                        (not (string-empty-p (car lines)))
                        (sw-claude--prose-line-p (car lines)))
              (setq seg (pop lines))
              (setq line (concat line " " seg)))
            (push line out)))
        (mapconcat #'identity (nreverse out) "\n")))))

(defun sw-claude--filter-copy (clean filter beg end delete)
  "Return the copy of BEG to END by FILTER, passed through CLEAN.
FILTER is the `filter-buffer-substring-function' it is around, called
with BEG, END and DELETE, CLEAN is called with the copy and what
`sw-claude--gutter-left' says of its start, taken before DELETE
changes the buffer."
  (let ((gutter (sw-claude--gutter-left (min beg end)))
        (text (funcall filter beg end delete)))
    (if (stringp text)
        (funcall clean text gutter)
      text)))

(defun sw-claude--filter-session-copy (filter beg end &optional delete)
  "Around FILTER, eat's `filter-buffer-substring-function', clean a copy.
Line mode starts each row of the session's word with a gutter, the
native TUI pads each line to the terminal width and indents
everything by two spaces, and both hard-wrap prose, see
`sw-claude--clean-copy'.  eat's own filter, which joins the rows it
wrapped itself and drops the invisible spaces it lays out wide
characters with, runs first, on BEG to END, DELETE told as it is."
  (sw-claude--filter-copy #'sw-claude--clean-copy filter beg end delete))

(defun sw-claude--filter-output-copy (filter beg end &optional delete)
  "Around FILTER, copy BEG to END of the launcher's output without the gutter.
That of line mode, see `sw-claude--strip-gutter', DELETE told as it
is.  The launcher writes to a pipe there, not to a terminal: a line
is as long as it is, none is wrapped."
  (sw-claude--filter-copy #'sw-claude--strip-gutter filter beg end delete))

;; Same trick as claude-airlock: keep Claude's TUI off the
;; alternate screen so eat scrollback works when running `claude'
;; from a plain eat shell.  Inherited by every Emacs subprocess,
;; harmless outside Claude.
(setenv "CLAUDE_CODE_DISABLE_ALTERNATE_SCREEN" "1")

(declare-function eat-term-end "eat" (terminal))

(defun sw-claude--scrolled-back-p (win)
  "Non-nil if WIN is scrolled away from the end of its terminal."
  (and (window-live-p win)
       (bound-and-true-p eat-terminal)
       (not (pos-visible-in-window-p
             (eat-term-end eat-terminal) win t))))

(defun sw-claude--keep-scroll (orig-fn buffer)
  "Around advice for `eat--process-output-queue' on BUFFER.
ORIG-FN is the original function.  Claude repaints its TUI
constantly, and eat writes output at point then recenters the
window on the terminal cursor, so a scrolled-back window is
dragged to the bottom within milliseconds.  While the window is
scrolled back, put point and the window start back where the user
left them.  Typing resumes following, eat forces a scroll sync
when it sends input."
  (if (not (and (buffer-live-p buffer)
                (sw-claude--buffer-p buffer)))
      (funcall orig-fn buffer)
    (with-current-buffer buffer
      (let* ((win (get-buffer-window buffer))
             (frozen (sw-claude--scrolled-back-p win))
             (pt (and frozen (point-marker)))
             (start (and frozen (copy-marker (window-start win)))))
        (unwind-protect
            (funcall orig-fn buffer)
          (when frozen
            (when (window-live-p win)
              (set-window-start win start t)
              (set-window-point win pt))
            (goto-char pt)
            (set-marker pt nil)
            (set-marker start nil)))))))

(with-eval-after-load 'eat
  (advice-add 'eat--process-output-queue
              :around #'sw-claude--keep-scroll))

(defun sw-claude--follow-at-bottom (windows)
  "Add to WINDOWS, those eat follows, the Claude windows at the bottom.
Filter return advice for `eat--synchronize-scroll-windows'.  eat only
follows a window while its point is on the terminal cursor, and a
wheel scroll, a click or isearch moves it off, so the window stays
put, even once back at the bottom, until a key is typed.  A window
of a Claude buffer that shows the cursor follows again, one scrolled
up past the prompt stays where it is, as does one with an active
region, so that text can be selected."
  (if (not (and (derived-mode-p 'eat-mode)
                (bound-and-true-p eat-terminal)
                (sw-claude--buffer-p (current-buffer))
                (not (region-active-p))))
      windows
    (let ((cursor (eat-term-display-cursor eat-terminal)))
      (append windows
              (seq-filter (lambda (window)
                            (and (not (memq window windows))
                                 (pos-visible-in-window-p cursor window)))
                          (get-buffer-window-list))))))

(with-eval-after-load 'eat
  (advice-add 'eat--synchronize-scroll-windows
              :filter-return #'sw-claude--follow-at-bottom))

(defconst sw-claude-commit-prompt
  "Commit the changes of this repo (staged, unstaged and untracked), one \
logical commit per unrelated change, each with a clear one-line message \
and a short body when useful. Fold a change that belongs to an unpushed \
commit (git log @{upstream}.., all of them without an upstream) into it \
with an amend or a fixup and autosquash rebase. Never rewrite pushed \
commits, never push. Only commit: no linters, formatters, tests or builds, \
no file edits, even if other instructions ask for them."
  "Prompt sent to the ephemeral Claude session by `sw-claude-commit'.")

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

(defun sw-claude-ephemeral (name prompt &optional model on-success)
  "Run PROMPT in an ephemeral sandboxed Claude session.
Launches the launcher's line mode in a fresh Docker container that is
removed when it exits, PROMPT on its input then the end of it: line
mode leaves once Claude has done with it.  The session is unlisted
(the launcher's --unlisted): /resume and --continue pass it over, its
trace is kept as any session's.  What the session does, its tool
calls, its network and its replies, is followed in a *claude-NAME*
buffer (holding the last run), shown without being selected, and
appended on exit to `sw-claude-ephemeral-log-file'.  Notifies when the
run finishes.  MODEL, when non-nil, is passed to claude --model (an
alias like \"sonnet\" or a full model ID), otherwise the default model
is used.  ON-SUCCESS, when non-nil, is called with no arguments after a
successful run, with `default-directory' set to the run directory."
  (let* ((default-directory (sw-claude--project-dir))
         (dir default-directory)
         (bufname (format "*claude-%s*" name))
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
                (let ((ok (zerop (process-exit-status proc))))
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (when-let* ((report (sw-claude--launcher-report)))
                        (sw-claude--show-report bufname report)))
                    (sw-claude--output-filter
                     proc (format "=== exit %d\n\n" (process-exit-status proc)))
                    (with-current-buffer buffer
                      (make-directory
                       (file-name-directory sw-claude-ephemeral-log-file) t)
                      (write-region (point-min) (point-max)
                                    sw-claude-ephemeral-log-file
                                    t 'silent)))
                  (sw-claude-notify
                   (format "Claude %s" name)
                   (if ok "Done" (format "Failed, see %s" bufname)))
                  (message "claude-%s %s, output in %s"
                           name (if ok "done" "failed") bufname)
                  (when (and ok on-success)
                    (let ((default-directory dir))
                      (funcall on-success)))))))))
      (process-send-string proc input)
      (process-send-eof proc))
    ;; Windows that already show the buffer follow the new run too
    (with-current-buffer buffer
      (goto-char (point-max))
      (dolist (window (get-buffer-window-list buffer nil t))
        (set-window-point window (point-max))))
    (display-buffer buffer)
    (message "claude-%s running, following it in %s" name bufname)))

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
        (require 'pinentry)
        (pinentry-start 'quiet)
        ;; git-sign-unpushed (dotfiles) aborts the rebase when signing
        ;; fails, so a missed passphrase prompt never leaves HEAD detached
        (sw-run-async '("git" "sign-unpushed")
                      (lambda ()
                        (message "claude-commit done, commits signed"))))
    (message "claude-commit done, no upstream so commits left unsigned")))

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
       'sw-claude "No git identity on the host, commit identities unchecked"))
     (wrong
      (let* ((count (sw-claude--git "rev-list" "--count" range))
             (said (format "%s commit(s) of claude-commit carry %s instead of %s"
                           count (string-join wrong ", ") identity))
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

(defun sw-claude-commit ()
  "Stage and commit the repo changes with an ephemeral sandboxed Claude.
Claude groups the changes into logical commits, never pushes and never
credits itself.  Once done, the new commits are given the host's git
identity when the sandbox committed with another one, see
`sw-claude--fix-commit-identity', and are re-signed on the host."
  (interactive)
  (let ((default-directory
         (or (locate-dominating-file default-directory ".git")
             (user-error "Not in a git repository"))))
    (let ((before (sw-claude--git "rev-parse" "--verify" "-q" "HEAD")))
      (sw-claude-ephemeral "commit" sw-claude-commit-prompt "sonnet"
                           (lambda ()
                             (sw-claude--fix-commit-identity before)
                             (sw-claude--resign-commits))))))

(provide 'sw-claude)
;;; sw-claude.el ends here
