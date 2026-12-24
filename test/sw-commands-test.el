;;; sw-commands-test.el --- Tests of sw-commands -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'sw-test-helpers)
(require 'sw-commands)
(require 'sw-workspaces)
(require 'sw-claude)

(defun sw-commands-test--killed (text)
  "Return what `sw-backward-kill-word' would kill at the end of TEXT."
  (with-temp-buffer
    (insert text)
    (buffer-substring (sw--backward-kill-word-boundary (point)) (point))))

(ert-deftest sw-commands-test-backward-kill-word-boundary ()
  (should (equal (sw-commands-test--killed "foo bar") "bar"))
  ;; Stops at underscores and hyphens, and takes them with the word
  ;; before them when they end the text
  (should (equal (sw-commands-test--killed "foo_bar") "bar"))
  (should (equal (sw-commands-test--killed "foo-bar") "bar"))
  (should (equal (sw-commands-test--killed "foo_") "foo_"))
  (should (equal (sw-commands-test--killed "x foo--") "foo--"))
  ;; One space goes with the word before it, more go on their own
  (should (equal (sw-commands-test--killed "foo bar ") "bar "))
  (should (equal (sw-commands-test--killed "foo bar   ") "   "))
  ;; Punctuation goes with the word before it
  (should (equal (sw-commands-test--killed "x = foo.bar()") "bar()"))
  (should (equal (sw-commands-test--killed "") "")))

(ert-deftest sw-commands-test-notes-slug ()
  (should (equal (sw-notes--slug "Hello, World!") "hello-world"))
  (should (equal (sw-notes--slug "  --Meeting  2026/12/16--  ")
                 "meeting-2026-12-16"))
  (should (equal (sw-notes--slug "already-a-slug") "already-a-slug"))
  ;; Letters outside ASCII are dropped
  (should (equal (sw-notes--slug "Café") "caf"))
  (should (equal (sw-notes--slug "!!!") "")))

;;; Killing a buffer

(defun sw-commands-test--said-of-killing (buffer)
  "Kill BUFFER with `sw-kill-buffer', return what it said."
  (let (said)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args)
                 (setq said (apply #'format format args)))))
      (with-current-buffer buffer
        (sw-kill-buffer)))
    said))

(ert-deftest sw-commands-test-kill-buffer-says-what-it-did ()
  (let ((buffer (get-buffer-create "sw-commands-test")))
    (with-current-buffer buffer
      (add-hook 'kill-buffer-query-functions #'ignore nil t))
    (should-not (sw-commands-test--said-of-killing buffer))
    (should (buffer-live-p buffer))
    (with-current-buffer buffer
      (remove-hook 'kill-buffer-query-functions #'ignore t))
    (should (equal (sw-commands-test--said-of-killing buffer)
                   "Killed buffer: sw-commands-test"))
    (should-not (buffer-live-p buffer))))

;;; Killing everything

(defun sw-commands-test--kill-all (from)
  "Kill all buffers with a Claude session running, return its launcher.
FROM is where the command is run: `session' for the buffer of the
session, `workspace' for another workspace than that of the session,
else another buffer of the same workspace."
  (let* ((inhibit-message t)
         (sw-workspace-buffer-alist nil)
         (session (get-buffer-create "*claude:/tmp/:default*"))
         (launcher (sw-test-start-launcher session)))
    (set-frame-parameter nil 'tabs nil)
    (tab-bar-rename-tab "main")
    (switch-to-buffer session)
    (sw-claude--watch-session)
    (sw-workspace--track-buffer (selected-frame))
    (pcase from
      ('session)
      ('workspace (sw-workspace-new))
      (_ (switch-to-buffer (get-buffer-create "sw-commands-test"))))
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (sw-kill-all-projects-and-buffers))
    launcher))

(ert-deftest sw-commands-test-kill-all-ends-sessions-through-the-launcher ()
  (dolist (from '(session workspace buffer))
    (ert-info ((format "From %s" from))
      (let* ((launcher (sw-commands-test--kill-all from))
             (session (process-buffer launcher)))
        (unwind-protect
            (progn
              ;; Kept until the launcher is done
              (should (buffer-live-p session))
              (should (sw-test-launcher-told-p launcher))
              (should-not (get-buffer "sw-commands-test"))
              (should (equal (sw-workspace--get-names) '("main"))))
          (when (process-live-p launcher)
            (delete-process launcher))
          (when (buffer-live-p session)
            (kill-buffer session)))))))

(provide 'sw-commands-test)
;;; sw-commands-test.el ends here
