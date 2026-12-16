;;; sw-claude-tmux.el --- Claude sessions in tmux -*- lexical-binding: t -*-

;;; Commentary:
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

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sw-claude-core)

;;; Talking to tmux

(defconst sw-claude--tmux-check-seconds 1
  "Seconds between two looks for the tmux client of a buffer.")

(defvar-local sw-claude--tmux-expected nil
  "Non-nil when the launcher of this buffer runs its session in tmux.")

(defvar-local sw-claude--tmux-socket nil
  "The socket of the tmux server the session of this buffer runs in.")

(defvar-local sw-claude--tmux-timer nil
  "The timer that looks for the tmux client of this buffer.")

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

;;; A session over in its window

(defconst sw-claude--held-regexp
  (concat "^claude-airlock: done\\(?: with status [0-9]+\\)?,"
          " Enter closes this window[ \t]*$")
  "What the launcher says in its tmux window once its session is over.")

(defvar-local sw-claude--window-held nil
  "Non-nil once the session of this buffer is over in its tmux window.")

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

;;; Sessions that no buffer shows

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

(provide 'sw-claude-tmux)
;;; sw-claude-tmux.el ends here
