;;; sw-claude-tmux-test.el --- Tests of sw-claude-tmux -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  A fake tmux stands in for the real one, and
;; sockets no server of tmux listens on for those of the sessions.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sw-test-helpers)
(require 'sw-claude-tmux)

;;; A session over in its window

(ert-deftest sw-claude-tmux-test-held-report ()
  (should (equal (sw-claude--held-report
                  (concat "output\nclaude-airlock: review a.txt\n"
                          "claude-airlock: done, Enter closes this window  \n\n"))
                 "claude-airlock: review a.txt"))
  (should-not (sw-claude--held-report
               (concat "output\nclaude-airlock: done with status 1,"
                       " Enter closes this window\n"))))

;;; Talking to tmux

(ert-deftest sw-claude-tmux-test-tmux-socket-in ()
  (sw-test-with-temp-dir
    (let ((process-environment (cons (concat "XDG_STATE_HOME="
                                             default-directory)
                                     process-environment)))
      (make-directory (sw-claude--tmux-dir) t)
      (let ((socket (expand-file-name "proj-default" (sw-claude--tmux-dir))))
        (should (equal (sw-claude--tmux-socket-in
                        (format "tmux -u -S %s -f /dev/null attach" socket))
                       socket))
        (should-not (sw-claude--tmux-socket-in
                     "tmux -S /elsewhere/proj-default attach"))
        (should-not (sw-claude--tmux-socket-in nil))))))

;;; Sessions that no buffer shows

(defconst sw-claude-tmux-test--tmux
  "name=$(basename \"$3\")
case \"$6\" in
  list-sessions) cat \"$3.session\" ;;
  show-environment) cat \"$3.environment\" ;;
  list-panes) [ \"$9\" = \"=$name\" ] && echo '%3 4321' ;;
  *) exit 2 ;;
esac 2>/dev/null
"
  "A fake tmux, as `sw-claude--tmux' calls it.
What it says of a session is in the files next to its socket, it fails
without them.")

(defun sw-claude-tmux-test--make-session (name &optional said environment)
  "Make the socket of a session, NAME, in the directory of the sockets.
SAID is what tmux says of the session, ENVIRONMENT the variable it
started with, nil when tmux fails to say."
  (let ((socket (expand-file-name name (sw-claude--tmux-dir))))
    (delete-process (make-network-process
                     :name "sw-claude-tmux-test" :server t :noquery t
                     :family 'local :service socket))
    (when said
      (write-region said nil (concat socket ".session") nil 'silent))
    (when environment
      (write-region environment nil (concat socket ".environment")
                    nil 'silent))
    socket))

(defun sw-claude-tmux-test--call-with-sessions (fn)
  "Call FN in a directory with the projects a and b, and sessions of theirs."
  (sw-test-with-temp-dir
    (let ((process-environment (cons (concat "XDG_STATE_HOME="
                                             default-directory)
                                     process-environment)))
      (make-directory (sw-claude--tmux-dir) t)
      (make-directory "a")
      (make-directory "b")
      (sw-claude-tmux-test--make-session
       "a-default" (format "a-default\t0\t%s\n" (expand-file-name "a"))
       "CLAUDE_BUFFER_NAME=*claude:/srv/a/:default*\n")
      (sw-claude-tmux-test--make-session
       "b-fix" (format "b-fix\t2\t%s\n" (expand-file-name "b")))
      (sw-test-with-fake-program "tmux" sw-claude-tmux-test--tmux
        (funcall fn)))))

(defun sw-claude-tmux-test--names (sessions)
  "Return the names of SESSIONS, sorted."
  (sort (mapcar #'sw-claude--tmux-session-name sessions) #'string<))

(ert-deftest sw-claude-tmux-test-sessions ()
  (sw-claude-tmux-test--call-with-sessions
   (lambda ()
     ;; A server that is gone, one with a session of another name, and a
     ;; file that is no socket, are no sessions
     (sw-claude-tmux-test--make-session "gone")
     (sw-claude-tmux-test--make-session "other" "name\t0\t/srv\n")
     (let ((file (sw-claude-tmux-test--make-session
                  "file" "file\t0\t/srv\n")))
       (delete-file file)
       (write-region "" nil file nil 'silent))
     (let ((sessions (sw-claude--tmux-sessions)))
       (should (equal (sw-claude-tmux-test--names sessions)
                      '("a-default" "b-fix")))
       (pcase-let ((`(,a ,b) (seq-sort-by #'sw-claude--tmux-session-name
                                          #'string< sessions)))
         (should (equal (sw-claude--tmux-session-project a)
                        (expand-file-name "a")))
         (should (equal (sw-claude--tmux-session-buffer-name a)
                        "*claude:/srv/a/:default*"))
         (should (equal (sw-claude--tmux-session-label a t)
                        "a-default [tmux, detached]"))
         ;; Started elsewhere than in Emacs
         (should-not (sw-claude--tmux-session-buffer-name b))
         (should (equal (sw-claude--tmux-session-label b t)
                        "b-fix [tmux, attached elsewhere]")))))))

(ert-deftest sw-claude-tmux-test-sessions-without-tmux ()
  (sw-claude-tmux-test--call-with-sessions
   (lambda ()
     (let ((sw-claude-tmux-program "sw-claude-tmux-test-missing"))
       (should-not (sw-claude--tmux-sessions))
       (should-not (sw-claude--tmux "/nowhere" "list-sessions"))))))

(ert-deftest sw-claude-tmux-test-detached-sessions ()
  (sw-claude-tmux-test--call-with-sessions
   (lambda ()
     (should (equal (sw-claude-tmux-test--names (sw-claude--detached-sessions))
                    '("a-default" "b-fix")))
     (should (equal (sw-claude-tmux-test--names
                     (sw-claude--detached-sessions (expand-file-name "b/")))
                    '("b-fix")))
     ;; Not the one a buffer shows
     (with-temp-buffer
       (setq sw-claude--tmux-socket
             (expand-file-name "b-fix" (sw-claude--tmux-dir)))
       (should (equal (sw-claude-tmux-test--names
                       (sw-claude--detached-sessions))
                      '("a-default")))))))

(ert-deftest sw-claude-tmux-test-pane ()
  (sw-claude-tmux-test--call-with-sessions
   (lambda ()
     (should (equal (sw-claude--tmux-pane
                     (expand-file-name "b-fix" (sw-claude--tmux-dir)))
                    '("%3" . 4321))))))

(provide 'sw-claude-tmux-test)
;;; sw-claude-tmux-test.el ends here
