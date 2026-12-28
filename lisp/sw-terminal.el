;;; sw-terminal.el --- SSH, TRAMP and external terminals -*- lexical-binding: t -*-

;;; Commentary:
;; The SSH config files and their hosts, TRAMP remote editing, terminal
;; windows outside Emacs, and the clipboard, cursor and mouse of the one
;; Emacs runs in.
;; The terminal inside Emacs, eat, is in sw-eat.el.

;;; Code:

(require 'sw-lib)

;;; Clipboard

;; In tmux Emacs does not ask the terminal what it supports.  With this what
;; is copied goes through it, to the clipboard of the device in front of the
;; user, as that of a tablet over SSH.  tmux needs `set-clipboard on'
(setq xterm-tmux-extra-capabilities '(modifyOtherKeys setSelection))

;; Termux takes 8192 characters, "52;c;" included, and prints the rest
(setq xterm-max-cut-length 8187)

;;; Cursor

;; The colour of the theme, as in a graphical frame.  That of the terminal can
;; be made for a dark background, and hard to see on a light one
(setq xterm-update-cursor 'color)

;;; Mouse

(defun sw-terminal-tmux-mouse ()
  "Turn on the mouse when the terminal of the selected frame is tmux.
Emacs only does it by itself in the terminals it knows.  On a tablet
swiping then scrolls.  Outside tmux it stays off: in Termux a tap would
no longer open the keyboard, which `mouse on' in tmux does already."
  (when (string-prefix-p "tmux" (or (tty-type) ""))
    (xterm-mouse-mode 1)))

(add-hook 'tty-setup-hook #'sw-terminal-tmux-mouse)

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

(defun sw-tramp-connect ()
  "Open remote SSH connection with TRAMP."
  (interactive)
  (find-file (read-file-name "SSH target: " "/scp:")))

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
