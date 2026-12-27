;;; sw-claude-launcher.el --- The Claude launcher's own commands -*- lexical-binding: t -*-

;;; Commentary:
;; What the claude-airlock launcher does besides running a session:
;; its output in a buffer of its own, the upkeep of the sandbox image,
;; the egress filter and its allowlist, and the trace of what the
;; sessions of a project did, or do as they go.

;;; Code:

(require 'seq)
(require 'ansi-color)
(require 'transient)
(require 'sw-lib)
(require 'sw-claude-core)
(require 'sw-claude-copy)

;;; The launcher's output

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

(defun sw-claude--sandbox-root ()
  "Return the claude-airlock checkout the launcher belongs to."
  (file-name-directory
   (directory-file-name
    (file-name-directory (file-truename sw-claude-airlock-script)))))

(defun sw-claude-upgrade-sandbox ()
  "Refresh the pinned versions of the Claude Docker sandbox image.
Those of `sw-claude-airlock-checkout', to be committed there.  Run
`sw-claude-rebuild-sandbox' afterwards to build the new image, once
they are pulled where the launcher runs from another clone."
  (interactive)
  (compile (shell-quote-argument
            (expand-file-name "docker/update-pins.py"
                              sw-claude-airlock-checkout))))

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
         (choice (completing-read "Session: "
                                  (sw-completion-table-in-order sessions)
                                  nil t)))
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

(provide 'sw-claude-launcher)
;;; sw-claude-launcher.el ends here
