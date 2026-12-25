;;; sw-lib.el --- Shared utilities -*- lexical-binding: t -*-

;;; Commentary:
;; Small helper functions shared across modules.

;;; Code:

(require 'subr-x)

(defun sw-string-blank-line-p (line)
  "Non-nil if LINE holds nothing but spaces and tabs."
  (string-match-p "\\`[ \t]*\\'" line))

(defun sw-string-common-indent (str)
  "Return the leading whitespace common to the non-blank lines of STR.
Spaces and tabs alike, so that lines indented with tabs, or a mix,
count as much as those indented with spaces."
  (let (common)
    (dolist (line (split-string str "\n"))
      (unless (sw-string-blank-line-p line)
        (string-match "\\`[ \t]*" line)
        (let ((indent (match-string 0 line)))
          (setq common
                (if (not common)
                    indent
                  (let ((comparison (compare-strings common nil nil
                                                     indent nil nil)))
                    (if (eq comparison t)
                        common
                      (substring common 0 (1- (abs comparison))))))))))
    (or common "")))

(defun sw-string-reindent (str old-indent new-indent)
  "Replace OLD-INDENT, which starts each non-blank line of STR, by NEW-INDENT.
OLD-INDENT is what `sw-string-common-indent' returns for STR, or the
empty string to indent STR by NEW-INDENT.  Blank lines are left as
they are."
  (mapconcat (lambda (line)
               (if (sw-string-blank-line-p line)
                   line
                 (concat new-indent (string-remove-prefix old-indent line))))
             (split-string str "\n")
             "\n"))

(defun sw-ensure-cli (program)
  "Signal a user error unless PROGRAM is found in PATH."
  (unless (executable-find program)
    (user-error "%s not found in PATH" program)))

(defun sw-run-async (command &optional on-success on-output)
  "Run COMMAND (a list of program and arguments) asynchronously.
Report the outcome in the echo area. Call ON-SUCCESS with no
arguments once the process exits successfully.  Call ON-OUTPUT with
all that COMMAND has printed so far, each time it prints more: one
that waits for its user would else say so to nobody."
  (let ((cmd (string-join command " ")))
    (message "%s..." cmd)
    (make-process
     :name (car command)
     :buffer (generate-new-buffer (format " *%s*" (car command)))
     :command command
     :filter
     (lambda (proc string)
       (internal-default-process-filter proc string)
       (when on-output
         (funcall on-output (with-current-buffer (process-buffer proc)
                              (buffer-string)))))
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (let* ((buffer (process-buffer proc))
                ;; Killing the buffer is what ended COMMAND if it is gone
                (output (if (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (string-trim (buffer-string)))
                          "its buffer was killed")))
           (if (zerop (process-exit-status proc))
               (progn
                 (message "%s: done" cmd)
                 (when on-success (funcall on-success)))
             (message "%s failed: %s" cmd output))
           (when (buffer-live-p buffer)
             (kill-buffer buffer))))))))

(defun sw-command-buffer (name command)
  "Run COMMAND (a list of program and arguments) and show its output.
The output streams into a read-only buffer called NAME, which is
displayed right away so slow commands do not block Emacs."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (special-mode))
    (pop-to-buffer buffer)
    (make-process
     :name (car command)
     :buffer buffer
     :command command
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (when-let* ((win (get-buffer-window (process-buffer proc))))
           (set-window-point win 1)))))))

(defun sw-notify (title message)
  "Display a desktop notification with TITLE and MESSAGE.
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

(defun sw-completion-table-in-order (candidates)
  "Return a completion table of CANDIDATES that keeps their order.
Completion UIs then sort them neither by name nor by history.
CANDIDATES is anything `complete-with-action' takes, such as a list
of strings or an alist."
  (lambda (string pred action)
    (if (eq action 'metadata)
        '(metadata (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action candidates string pred))))

(defun sw-toggle-window (buffer start)
  "Delete the window showing BUFFER if there is one, otherwise call START.
BUFFER may be nil when it does not exist yet."
  (if-let* ((win (and buffer (get-buffer-window buffer))))
      (delete-window win)
    (funcall start)))

(provide 'sw-lib)
;;; sw-lib.el ends here
