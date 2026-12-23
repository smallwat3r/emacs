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
