;;; sw-terminal.el --- Terminal and TRAMP configuration -*- lexical-binding: t -*-

;;; Commentary:
;; eat terminal emulator, TRAMP remote editing, and SSH helpers.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sw-lib)

;;; SSH config files

(defconst sw-ssh-config-files
  '("~/.ssh/config"
    "~/.ssh/work"
    "~/.ssh/private")
  "List of user SSH config files used for TRAMP and SSH helpers.")

(add-to-list 'auto-mode-alist
             '("/\\.ssh/\\(?:work\\|private\\)\\'" . ssh-config-mode))

;;; SSH helpers

(defun sw-ssh-config-hosts ()
  "Return a list of SSH host aliases from `sw-ssh-config-files'.
Parses config files fresh each call (fast enough that caching is unnecessary)."
  (let ((hosts '()))
    (dolist (file sw-ssh-config-files)
      (setq file (expand-file-name file))
      (when (file-readable-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (while (re-search-forward "^[Hh]ost[ \t]+\\(.+\\)$" nil t)
            (let ((raw (match-string 1)))
              (dolist (h (split-string raw "[ \t]+" t))
                (when (string-match-p
                       "\\`[a-zA-Z0-9._-]+\\'" h)
                  (push h hosts))))))))
    (delete-dups hosts)))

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

(defun sw-tramp-connect ()
  "Open remote SSH connection with TRAMP."
  (interactive)
  (find-file (read-file-name "SSH target: " "/scp:")))

;;; The 16 ANSI colours

(defconst sw-terminal-palette
  ["#000000" "#aa0000" "#00aa00" "#aa5500"
   "#0000aa" "#aa00aa" "#00aaaa" "#555555"
   "#444444" "#cc0000" "#00cc00" "#cc7700"
   "#0000cc" "#cc00cc" "#00cccc" "#333333"]
  "The 16 ANSI colours, picked to read well on a light background.
In the order of the escape codes: black, red, green, yellow, blue,
magenta, cyan and white, then their bright variants.")

;; The stock faces are made for a dark background, their yellow, green
;; and cyan wash out on a light one.  They colour every buffer that
;; goes through ansi-color: compilation, Magit processes, the output
;; of the Claude sandbox launcher.
(with-eval-after-load 'ansi-color
  (let ((names '("black" "red" "green" "yellow"
                 "blue" "magenta" "cyan" "white")))
    (seq-do-indexed
     (lambda (colour index)
       (let ((face (intern (format "ansi-color-%s%s"
                                   (if (< index 8) "" "bright-")
                                   (nth (mod index 8) names)))))
         (set-face-attribute face nil
                             :foreground colour :background colour)))
     sw-terminal-palette)))

;;; Eat - Emulate A Terminal

(defvar eat-terminal)
(defvar eat--synchronize-scroll-function)
(defvar eat--install-path)
(defvar eat-term-terminfo-directory)
(declare-function eat--synchronize-scroll-windows "eat"
                  (&optional force-selected))
(declare-function eat--adjust-process-window-size "eat" (process windows))
(declare-function eat-term-send-string "eat" (terminal string))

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
  (eat-tramp-shells '(("ssh"    . "/bin/bash")
                      ("scp"    . "/bin/bash")
                      ("sshx"   . "/bin/bash")
                      ("docker" . "/bin/sh")))
  :config
  ;; eat ships 32-bit terminfo entries, which the ncurses macOS links
  ;; /bin/zsh against cannot read.  zsh then has no cursor movement and
  ;; echoes typed letters twice.  Apple's own tic writes the older
  ;; format, which everything reads.  Kept out of elpaca/, a rebuild
  ;; would restore the shipped entries.
  (when sw-is-mac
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

  (seq-do-indexed
   (lambda (colour index)
     (set-face-attribute (intern (format "eat-term-color-%d" index)) nil
                         :foreground colour))
   sw-terminal-palette)

  ;; Evil integration: switch eat modes based on evil state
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

  (add-hook 'evil-insert-state-entry-hook #'sw-eat-evil-insert-enter)
  (add-hook 'evil-insert-state-exit-hook #'sw-eat-evil-insert-exit)

  ;; Start in insert state (semi-char mode) when opening eat
  (add-hook 'eat-mode-hook #'evil-insert-state)

  ;; Don't ask about running process when killing eat buffer
  (add-hook 'eat-exec-hook
            (lambda (proc)
              (set-process-query-on-exit-flag proc nil)))

  ;; Yank from kill ring into terminal
  (defun sw-eat-yank ()
    "Yank the last killed text into eat terminal."
    (interactive)
    (sw-eat--send (current-kill 0)))

  (defun sw-eat-backward-kill-word ()
    "Send backward-kill-word (M-backspace / ESC DEL) to terminal."
    (interactive)
    (sw-eat--send "\e\C-?"))

  (defun sw-eat-passthrough-toggle ()
    "Toggle full key passthrough, for SSH, screen and remote vim.
Every key reaches the terminal (eat char mode + evil emacs state,
so evil's insert-state map cannot steal Escape). Press M-RET to
toggle back."
    (interactive)
    (if (bound-and-true-p eat--char-mode)
        (progn (eat-semi-char-mode)
               (evil-insert-state))
      (evil-emacs-state)
      (eat-char-mode)))

  (defun sw-eat-interrupt ()
    "Send interrupt (C-c) to the eat terminal."
    (interactive)
    (sw-eat--send "\C-c"))

  ;; TRAMP integration: rename buffer, inject `e` function to open remote files
  (defun sw-eat-find-file-handler (path)
    "Open PATH in another window."
    (when (and path (not (string-empty-p path)))
      (find-file-other-window path)))

  (add-to-list 'eat-message-handler-alist '("find-file" . sw-eat-find-file-handler))

  (defun sw-eat--tramp-init-string (prefix)
    "Return shell initialization string for TRAMP with PREFIX."
    (format "export TERM=xterm-256color
e() { [ -z \"$1\" ] && { echo 'usage: e FILE' >&2; return 1; }; \
local f=\"$1\"; [[ \"$f\" != /* ]] && f=\"$PWD/$f\"; \
[ ! -e \"$f\" ] && { echo \"e: $f: no such file\" >&2; return 1; }; \
printf '\\033]51;e;M;%%s;%%s\\033\\\\' \"$(printf 'find-file' | base64)\" \
\"$(printf '%s%%s' \"$f\" | base64)\"; }
clear\n" prefix))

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
The init string goes out on the first terminal update, once the
remote shell has printed something, through a one-shot buffer-local
`eat-update-hook'. No polling timer to cancel on kill."
    (when-let* ((buf (process-buffer proc))
                (_ (buffer-live-p buf))
                (prefix (file-remote-p default-directory)))
      (with-current-buffer buf
        (rename-buffer (sw-eat--buffer-for-dir default-directory) t)
        (setq-local eat-enable-shell-integration nil)
        (letrec ((init (lambda ()
                         (remove-hook 'eat-update-hook init t)
                         (sw-eat--send-tramp-init proc prefix))))
          (add-hook 'eat-update-hook init nil t)))))

  (add-hook 'eat-exec-hook #'sw-eat-setup-tramp))

;;; Eat buffer management functions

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
Clears any existing input first."
  (when-let* ((proc (get-buffer-process buf)))
    (when (process-live-p proc)
      (with-current-buffer buf
        (eat-term-send-string eat-terminal "\C-u")
        (eat-term-send-string
         eat-terminal
         (format "cd %s\n"
                 (shell-quote-argument
                  (expand-file-name dir))))))))

(defun sw-eat-show (&optional here)
  "Show the project eat buffer and cd to the target directory.
Reuses the project eat buffer. If HERE is non-nil, cd to the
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

(defun sw-eat--current-input ()
  "Return current input in eat, or nil if empty.
Uses eat's shell integration prompt-end text property to locate
where user input begins (set via OSC 51 B/C sequences from the
zsh integration script). Uses point (terminal cursor) as the end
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

(defun sw-eat--kill-buffers (&optional keep-current)
  "Kill eat buffers in the current workspace.
If KEEP-CURRENT, spare the current buffer."
  (let ((count 0)
        (current (current-buffer)))
    (dolist (buf (sw-workspace-buffer-list))
      (when (and (eq (buffer-local-value 'major-mode buf) 'eat-mode)
                 (not (and keep-current (eq buf current)))
                 (not (string-prefix-p "*claude:" (buffer-name buf))))
        (kill-buffer buf)
        (cl-incf count)))
    (message "Killed %d eat buffer(s)" count)))

(defun sw-eat-kill-all ()
  "Kill all eat buffers."
  (interactive)
  (sw-eat--kill-buffers))

(defun sw-eat-kill-other ()
  "Kill all eat buffers except the current one."
  (interactive)
  (sw-eat--kill-buffers t))

;;; External terminal helpers

(defun sw-terminal-here--default-directory ()
  "Return directory where external terminal should start.
Uses current file's directory if visiting a file, otherwise home."
  (or (when buffer-file-name
        (file-name-directory buffer-file-name))
      (expand-file-name "~")))

(defun sw-terminal-here--pick-terminal ()
  "Return terminal emulator name for this system.
Uses kitty on macOS, foot on Linux."
  (cond
   (sw-is-mac "kitty")
   (t "foot")))

;; No shell in between: the directory comes from `default-directory'
;; and the argv is passed as a list, so paths and hosts need no quoting.
(defun sw-terminal-here ()
  "Open a terminal window in the current directory."
  (interactive "@")
  (let* ((term (sw-terminal-here--pick-terminal))
         (default-directory (sw-terminal-here--default-directory))
         (process-environment (cons "INSIDE_EMACS=1" process-environment)))
    (sw-ensure-cli term)
    (start-process "terminal-here" nil term)
    (message "Terminal is ready!")))

(defun sw-ssh-external (host)
  "Open an external terminal and SSH to HOST.
Sets TERM to xterm-256color for remote compatibility, the hosts may not
know foot or kitty."
  (interactive
   (list (completing-read "SSH target: "
                          (sw-ssh-config-hosts)
                          nil nil)))
  (let ((term (sw-terminal-here--pick-terminal))
        (process-environment (cons "INSIDE_EMACS=1" process-environment)))
    (sw-ensure-cli term)
    (apply #'start-process "ssh-external" nil term
           (if (string= term "kitty")
               ;; kitty runs its arguments, it has no -e
               (list "-o" "term=xterm-256color" "ssh" host)
             (list "-t" "xterm-256color" "-e" "ssh" host)))
    (message "SSH to %s in %s" host term)))

;;; TRAMP configuration

(use-package tramp
  :ensure nil
  :defer t
  :custom
  (tramp-verbose 1)
  (tramp-auto-save-directory
   (expand-file-name "tramp-autosave" user-emacs-directory))
  (tramp-persistency-file-name
   (expand-file-name "tramp" user-emacs-directory))
  (tramp-use-connection-share nil)
  (remote-file-name-inhibit-cache 10)
  (remote-file-name-inhibit-locks t)

  :config
  ;; SSH completion from config files, shared across the ssh-based methods so
  ;; host completion works the same whether the path uses scp, ssh or rsync.
  (let ((sw-ssh-completion
         (append
          (mapcar (lambda (f)
                    (list 'tramp-parse-sconfig (expand-file-name f)))
                  sw-ssh-config-files)
          '((tramp-parse-sconfig "/etc/ssh_config")
            (tramp-parse-shosts  "/etc/hosts")
            (tramp-parse-shosts  "~/.ssh/known_hosts")))))
    (dolist (method '("scp" "ssh" "rsync"))
      (tramp-set-completion-function method sw-ssh-completion)))

  ;; Disable version control checks on remote files
  (setq vc-ignore-dir-regexp
        (format "\\(%s\\)\\|\\(%s\\)"
                vc-ignore-dir-regexp
                tramp-file-name-regexp)))

(provide 'sw-terminal)
;;; sw-terminal.el ends here
