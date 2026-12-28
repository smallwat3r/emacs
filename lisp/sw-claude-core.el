;;; sw-claude-core.el --- What the Claude modules share -*- lexical-binding: t -*-

;;; Commentary:
;; The parts of the Claude integration the other sw-claude modules
;; are built on: the launcher and the settings of its sessions, the
;; directory the sessions of a project run in, the names of their
;; buffers, and what the launcher says as a session ends.

;;; Code:

(require 'seq)
(require 'project)
(require 'sw-lib)

;;; The launcher and its sessions

(defcustom sw-claude-airlock-script
  (or (executable-find "claude-airlock")
      (expand-file-name "~/code/claude-airlock/bin/claude-airlock"))
  "Path to the Docker wrapper script for sandboxed Claude.
It lives in the claude-airlock repository, found on `exec-path'
or at its usual checkout."
  :type 'file
  :group 'tools)

(defcustom sw-claude-airlock-checkout "~/code/claude-airlock"
  "The claude-airlock checkout to work on.
The launcher may run from another clone, kept as it was pulled, see
`sw-claude-airlock-script'."
  :type 'directory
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

(defun sw-claude--project-dir ()
  "Return the directory the Claude sessions of the current buffer run in.
The root of its project, else the directory of its file, else
`default-directory'.  The launcher's commands for the project, such as
its trace and its shell, run there too, so that they find its sessions."
  (file-name-as-directory
   (expand-file-name
    (if-let* ((project (project-current)))
        (project-root project)
      (if buffer-file-name
          (file-name-directory buffer-file-name)
        default-directory)))))

;;; What the launcher says as a session ends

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
    (sw-notify "Claude sandbox"
               (format "%s left something to review" session))))

;;; Session buffers

;; A session runs in a buffer named *claude:DIR:INSTANCE*, DIR its
;; directory and INSTANCE its name among the sessions of DIR.  The
;; launcher gets that name as CLAUDE_BUFFER_NAME, and names the
;; container and the tmux session after the instance in it.

(defconst sw-claude--buffer-regexp
  "\\`\\*claude:\\([^:]+\\)\\(?::\\([^*]+\\)\\)?\\*\\'"
  "What the name of a session buffer is, its directory and its instance.")

(defun sw-claude--dir-name (dir)
  "Return how DIR is written in the name of a buffer.
The same for every path that leads to it, through a link or not."
  (file-name-as-directory (abbreviate-file-name (file-truename dir))))

(defun sw-claude--buffer-name (dir instance)
  "Return the name of the buffer of INSTANCE, a session in DIR."
  (format "*claude:%s:%s*" (sw-claude--dir-name dir) instance))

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

(provide 'sw-claude-core)
;;; sw-claude-core.el ends here
