;;; sw-eat.el --- The eat terminal emulator -*- lexical-binding: t -*-

;;; Commentary:
;; eat, Emulate A Terminal: how its buffers follow evil's states, the
;; terminals of a project or of a directory, zsh history in the
;; minibuffer, and a remote shell opened over TRAMP, which gets an `e'
;; command to open its files in Emacs.  Its colours are in sw-theme.el.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sw-lib)
(require 'sw-project)
(require 'sw-workspaces)

(defvar eat-terminal)
(defvar eat-enable-shell-integration)
(defvar eat--synchronize-scroll-function)
(defvar eat--install-path)
(defvar eat--semi-char-mode)
(defvar eat--char-mode)
(defvar eat-term-terminfo-directory)
(defvar eat-tramp-shells)
(defvar eat-message-handler-alist)
(declare-function eat--synchronize-scroll-windows "eat"
                  (&optional force-selected))
(declare-function eat--adjust-process-window-size "eat" (process windows))
(declare-function eat-term-send-string "eat" (terminal string))
(declare-function eat-term-send-string-as-yank "eat" (terminal args))
(declare-function eat-term-parameter "eat" (terminal parameter))
(declare-function eat-term-end "eat" (terminal))
(declare-function eat-semi-char-mode "eat" ())
(declare-function eat-emacs-mode "eat" ())
(declare-function eat-char-mode "eat" ())
(declare-function eat-mode "eat" ())
(declare-function eat-exec "eat" (buffer name command startfile switches))
(declare-function evil-insert-state "evil-states" (&optional arg))
(declare-function evil-emacs-state "evil-states" (&optional arg))

;;; Sending to the terminal

(defun sw-eat--follow-cursor ()
  "Put point and the selected window back on the terminal cursor.
eat only keeps following the cursor in a window whose point is
already on it, and forces it for keys it sends itself.  Anything
else that leaves point elsewhere, evil's normal state or a string
sent with `eat-term-send-string', makes it stop following."
  (when (bound-and-true-p eat-terminal)
    (funcall eat--synchronize-scroll-function
             (eat--synchronize-scroll-windows 'force-selected))))

(defun sw-eat--send (string)
  "Send STRING to the terminal as typed input, following the cursor."
  (when (bound-and-true-p eat-terminal)
    (sw-eat--follow-cursor)
    (eat-term-send-string eat-terminal string)))

(defun sw-eat--paste (text)
  "Send TEXT to the terminal as a paste, following the cursor.
What runs there, a shell or Claude Code, then takes the line breaks of
TEXT as text, and not each as Enter.  TEXT goes without its escape
characters, one of its sequences would end the paste ahead of the rest."
  (when (bound-and-true-p eat-terminal)
    (sw-eat--follow-cursor)
    (eat-term-send-string-as-yank eat-terminal
                                  (list (string-replace "\e" "" text)))))

(defun sw-eat-yank ()
  "Yank the last killed text into eat terminal."
  (interactive)
  (sw-eat--paste (current-kill 0)))

(defun sw-eat-backward-kill-word ()
  "Send backward-kill-word (M-backspace / ESC DEL) to terminal."
  (interactive)
  (sw-eat--send "\e\C-?"))

(defun sw-eat-interrupt ()
  "Send interrupt (C-c) to the eat terminal."
  (interactive)
  (sw-eat--send "\C-c"))

;;; Evil states

(defun sw-eat-evil-insert-enter ()
  "Switch to semi-char mode when entering insert state in eat.
Point goes back to the terminal cursor, normal state leaves it
wherever it was moved to."
  (when (and (derived-mode-p 'eat-mode)
             ;; eat-mode-hook enters insert state before the
             ;; process starts, eat errors without a terminal
             (bound-and-true-p eat-terminal))
    (unless (or (bound-and-true-p eat--semi-char-mode)
                ;; leave char mode (passthrough) alone
                (bound-and-true-p eat--char-mode))
      (eat-semi-char-mode))
    (sw-eat--follow-cursor)))

(defun sw-eat-evil-insert-exit ()
  "Switch to emacs mode when exiting insert state in eat."
  (when (and (derived-mode-p 'eat-mode)
             (bound-and-true-p eat-terminal)
             (bound-and-true-p eat--semi-char-mode))
    (eat-emacs-mode)))

(defun sw-eat-passthrough-toggle ()
  "Toggle full key passthrough, for SSH, screen and remote vim.
Every key reaches the terminal (eat char mode + evil emacs state,
so evil's insert-state map cannot steal Escape).  Press M-RET to
toggle back."
  (interactive)
  (if (bound-and-true-p eat--char-mode)
      (progn (eat-semi-char-mode)
             (evil-insert-state))
    (evil-emacs-state)
    (eat-char-mode)))

;;; Terminfo on macOS

(defun sw-eat--install-terminfo ()
  "Use terminfo entries for eat that macOS's ncurses can read.
eat ships 32-bit entries, which the ncurses macOS links /bin/zsh
against cannot read.  zsh then has no cursor movement and echoes
typed letters twice.  Apple's own tic writes the older format, which
everything reads.  Kept out of elpaca/, a rebuild would restore the
shipped entries."
  (let ((source (expand-file-name "eat.ti" eat--install-path))
        (dir (expand-file-name ".local/eat-terminfo" user-emacs-directory)))
    (when (file-newer-than-file-p source dir)
      (make-directory dir t)
      (let ((process-environment
             (cons (concat "TERMINFO=" dir) process-environment)))
        (if (eq 0 (call-process "/usr/bin/tic" nil nil nil "-x" source))
            (set-file-times dir)
          (delete-directory dir t))))
    (when (file-directory-p dir)
      (setq eat-term-terminfo-directory dir))))

;;; TRAMP

(defvar-local sw-eat--remote-prefix nil
  "The TRAMP prefix of the host a terminal was started on, nil if local.
Kept from the start of the terminal, as what it prints can change
`default-directory'.")

(defun sw-eat-find-file-handler (path)
  "Open PATH in another window, if on the host of this remote terminal.
Whatever a terminal prints can call this, a file shown with cat too,
so any other PATH is ignored.  PATH is compared as text, before TRAMP
sees it: a name with several hops, as in /ssh:other|ssh:host:, passes
for one of its last host, and TRAMP keeps its hops as proxies once it
has parsed it."
  (when (and sw-eat--remote-prefix
             (stringp path)
             (string-prefix-p (concat sw-eat--remote-prefix "/") path))
    (find-file-other-window path)))

(defun sw-eat--tramp-init-string (prefix)
  "Return the shell code that sets up a remote shell of TRAMP PREFIX.
PREFIX, such as /ssh:host:, is the start of the names of the remote
files in Emacs.  The code sets TERM, and defines `e FILE', which has
Emacs open FILE through `sw-eat-find-file-handler'.  It is POSIX sh,
for the /bin/sh of a container as much as bash, and PREFIX reaches it
quoted, as an argument of printf and never in its format."
  (concat
   "export TERM=xterm-256color\n"
   "e() { [ -n \"$1\" ] || { echo 'usage: e FILE' >&2; return 1; }; "
   "case \"$1\" in /*) ;; *) set -- \"$PWD/$1\" ;; esac; "
   "[ -e \"$1\" ] || { echo \"e: $1: no such file\" >&2; return 1; }; "
   "printf '\\033]51;e;M;%s;%s\\033\\\\' \"$(printf find-file | base64)\" "
   "\"$(printf '%s%s' " (shell-quote-argument prefix t)
   " \"$1\" | base64 | tr -d '\\n')\"; }\n"
   "clear\n"))

(defun sw-eat--send-tramp-init (proc prefix)
  "Size the terminal and send the TRAMP shell init for PREFIX to PROC.
The size goes through eat, so that its screen and the remote pty
agree on it: a pty one column wider than the screen breaks the
wrapping of long lines."
  (when (process-live-p proc)
    (when-let* ((size (eat--adjust-process-window-size
                       proc (get-buffer-window-list nil nil t))))
      (set-process-window-size proc (cdr size) (car size)))
    (process-send-string proc (sw-eat--tramp-init-string prefix))))

(defun sw-eat-setup-tramp (proc)
  "Configure eat for TRAMP: rename buffer, set TERM, inject `e` file opener.
For `eat-exec-hook', PROC is the process of the terminal.  The init
string goes out on the first terminal update, once the remote shell
has printed something, through a one-shot buffer-local
`eat-update-hook'.  No polling timer to cancel on kill."
  (when-let* ((buf (process-buffer proc))
              (_ (buffer-live-p buf))
              (prefix (file-remote-p default-directory)))
    (with-current-buffer buf
      (setq sw-eat--remote-prefix prefix)
      (rename-buffer (sw-eat--buffer-for-dir default-directory) t)
      (setq-local eat-enable-shell-integration nil)
      (letrec ((init (lambda ()
                       (remove-hook 'eat-update-hook init t)
                       (sw-eat--send-tramp-init proc prefix))))
        (add-hook 'eat-update-hook init nil t)))))

(defun sw-eat--no-query-on-exit (proc)
  "Do not ask about PROC, the process of a terminal, when killing it.
For `eat-exec-hook'."
  (set-process-query-on-exit-flag proc nil))

(use-package eat
  :commands (eat eat-project eat-other-window)
  :custom
  (eat-kill-buffer-on-exit t)
  (eat-enable-mouse t)
  ;; Default 128K chars is ~650 lines once Claude pads lines to window
  ;; width, long answers get truncated out of the buffer
  (eat-term-scrollback-size (* 4 1024 1024))
  (eat-enable-shell-integration nil)
  (eat-enable-shell-prompt-annotation nil)
  ;; Whatever a terminal prints could otherwise change its directory, to a
  ;; remote one too, which has TRAMP connect to that host
  (eat-enable-directory-tracking nil)
  (eat-tramp-shells '(("ssh"    . "/bin/bash")
                      ("scp"    . "/bin/bash")
                      ("sshx"   . "/bin/bash")
                      ("docker" . "/bin/sh")))
  :config
  (when sw-is-mac
    (sw-eat--install-terminfo))
  (add-hook 'evil-insert-state-entry-hook #'sw-eat-evil-insert-enter)
  (add-hook 'evil-insert-state-exit-hook #'sw-eat-evil-insert-exit)
  ;; Start in insert state (semi-char mode) when opening eat
  (add-hook 'eat-mode-hook #'evil-insert-state)
  (add-hook 'eat-exec-hook #'sw-eat--no-query-on-exit)
  (add-to-list 'eat-message-handler-alist
               '("find-file" . sw-eat-find-file-handler))
  (add-hook 'eat-exec-hook #'sw-eat-setup-tramp))

;;; Terminal buffers

(defun sw-eat--project-root ()
  "Return the project root directory or `default-directory'.
For remote directories, returns the remote default-directory."
  (sw-project-root-or-default t))

(defun sw-eat--buffer-for-dir (dir)
  "Return buffer name for eat terminal in DIR.
Remote directories use format `*eat@<remote>*', local use `*eat:<path>*'."
  (if (file-remote-p dir)
      (format "*eat@%s*" (file-remote-p dir))
    (format "*eat:%s*" (abbreviate-file-name dir))))

(defun sw-eat--new-buffer (dir display &optional name)
  "Create and show a new eat terminal buffer for DIR with optional NAME.
DISPLAY is called with the buffer to show it, before the shell
starts: eat sizes the terminal from the window of its buffer, and
without one the shell starts at 80x24 and draws its first prompt
for the wrong width.
For remote directories, uses TRAMP to connect.
For local directories, uses the user's default shell."
  (require 'eat)
  (let* ((default-directory dir)
         (buf-name (or name (generate-new-buffer-name
                             (sw-eat--buffer-for-dir dir))))
         (shell (if (file-remote-p dir)
                    (or (cdr (assoc (file-remote-p dir 'method)
                                    eat-tramp-shells))
                        "/bin/bash")
                  (or (getenv "SHELL") "/bin/bash")))
         (buffer (get-buffer-create buf-name)))
    (with-current-buffer buffer
      (unless (eq major-mode 'eat-mode)
        (eat-mode)))
    (funcall display buffer)
    (with-current-buffer buffer
      (unless (and (bound-and-true-p eat-terminal)
                   (eat-term-parameter eat-terminal 'eat--process))
        (eat-exec buffer buf-name shell nil nil)))
    buffer))

(defun sw-eat--determine-directory (here)
  "Return directory for eat buffer.
If HERE is non-nil, use current buffer's directory.
Otherwise, use project root or default-directory."
  (if here
      (or (and buffer-file-name (file-name-directory buffer-file-name))
          default-directory)
    (sw-eat--project-root)))

(defun sw-eat-here (&optional here)
  "Open a new eat buffer at the project root, replacing the current buffer.
If HERE is non-nil, open at current buffer's directory.
For remote directories, opens a shell on the remote host."
  (interactive "P")
  (require 'eat)
  (sw-eat--new-buffer (sw-eat--determine-directory here) #'switch-to-buffer))

(defun sw-eat--send-cd (buf dir)
  "Send a cd command to eat BUF to change to DIR.
Clears any existing input first.  The shell of a remote terminal gets
the name DIR has on its host, without the TRAMP prefix."
  (when-let* ((proc (get-buffer-process buf)))
    (when (process-live-p proc)
      (with-current-buffer buf
        (eat-term-send-string eat-terminal "\C-u")
        (eat-term-send-string
         eat-terminal
         (format "cd %s\n"
                 (shell-quote-argument
                  (file-local-name (expand-file-name dir)))))))))

(defun sw-eat-show (&optional here)
  "Show the project eat buffer and cd to the target directory.
Reuses the project eat buffer.  If HERE is non-nil, cd to the
current buffer's directory, otherwise cd to project root."
  (interactive "P")
  (require 'eat)
  (let* ((root (sw-eat--project-root))
         (dir (sw-eat--determine-directory here))
         (name (sw-eat--buffer-for-dir root))
         (existing (get-buffer name)))
    (if (not existing)
        (sw-eat--new-buffer root #'pop-to-buffer name)
      (pop-to-buffer existing)
      (sw-eat--send-cd existing dir))))

(defun sw-eat-here-current-buffer ()
  "Open an eat buffer from the current directory."
  (interactive)
  (sw-eat-here t))

(defun sw-eat-show-current-buffer ()
  "Show the project eat buffer and cd to the current directory."
  (interactive)
  (sw-eat-show t))

(defun sw-eat--kill-buffers (&optional keep-current)
  "Kill eat buffers in the current workspace.
If KEEP-CURRENT, spare the current buffer.  Claude sessions are eat
buffers too, they are left alone."
  (let* ((current (current-buffer))
         (count (seq-count
                 (lambda (buf)
                   (and (eq (buffer-local-value 'major-mode buf) 'eat-mode)
                        (not (and keep-current (eq buf current)))
                        (not (string-prefix-p "*claude:" (buffer-name buf)))
                        (kill-buffer buf)))
                 (sw-workspace-buffer-list))))
    (message "Killed %d eat buffer(s)" count)))

(defun sw-eat-kill-all ()
  "Kill all eat buffers."
  (interactive)
  (sw-eat--kill-buffers))

(defun sw-eat-kill-other ()
  "Kill all eat buffers except the current one."
  (interactive)
  (sw-eat--kill-buffers t))

;;; Zsh history

(defun sw-zsh-history-candidates (&optional limit)
  "Return recent unique zsh history lines (most recent first).
LIMIT defaults to 10000."
  (let* ((histfile (expand-file-name (or (getenv "HISTFILE") "~/.zsh_history")))
         (limit (or limit 10000))
         (cmd (format
               "H=%s; [ -r \"$H\" ] || exit 0; \
(tac -- \"$H\" 2>/dev/null || tail -r -- \"$H\") \
| awk -F';' '{sub(/^: [0-9]+:[0-9]+;/, \"\"); if (length($0) && !seen[$0]++) print}' \
| head -n %d"
               (shell-quote-argument histfile) limit)))
    (split-string (shell-command-to-string cmd) "\n" t)))

(defun sw-eat--current-input ()
  "Return current input in eat, or nil if empty.
Uses eat's shell integration prompt-end text property to locate
where user input begins (set via OSC 51 B/C sequences from the
zsh integration script).  Uses point (terminal cursor) as the end
boundary to exclude zsh autosuggestion ghost text."
  (when (and (derived-mode-p 'eat-mode)
             (bound-and-true-p eat-terminal))
    (let* ((cursor (point))
           (prompt-end
            (save-excursion
              (goto-char cursor)
              (or (previous-single-property-change
                   (point) 'eat--shell-prompt-end)
                  (eat-term-end eat-terminal))))
           (input (string-trim
                   (buffer-substring-no-properties
                    prompt-end cursor))))
      (unless (string-empty-p input) input))))

(defun sw--zsh-history-collection (history)
  "Return a completion table for HISTORY with ^ prefix filtering."
  (lambda (str pred action)
    (if (eq action 'metadata)
        '(metadata (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (let* ((prefix-p (string-prefix-p "^" str))
             (pattern (if prefix-p (substring str 1) str))
             (candidates
              (if prefix-p
                  (seq-filter
                   (lambda (h)
                     (string-prefix-p pattern h))
                   history)
                history)))
        (complete-with-action
         action candidates pattern pred)))))

(defun sw-eat-zsh-history-pick ()
  "Prompt from zsh history and insert into eat.
Current input becomes a prefix filter (^pattern)."
  (interactive)
  (require 'eat)
  (unless (bound-and-true-p eat-terminal)
    (user-error "No eat process in current buffer"))
  (let* ((history (sw-zsh-history-candidates))
         (_ (unless history
              (user-error "No zsh history found")))
         (input (sw-eat--current-input))
         (choice
          (completing-read
           "zsh history: "
           (sw--zsh-history-collection history)
           nil nil
           (if input (concat "^" input) ""))))
    (sw-eat--send (concat (and input "\C-u") choice))))

(provide 'sw-eat)
;;; sw-eat.el ends here
