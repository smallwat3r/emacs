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

(defvar consult-fd-args)
;; Not special by default, and `require' only sees a dynamic binding
(defvar features)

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
  ;; Letters lose their accents, those that are more than that are kept
  (should (equal (sw-notes--slug "Café crème à Paris") "cafe-creme-a-paris"))
  (should (equal (sw-notes--slug "ÉTÉ") "ete"))
  (should (equal (sw-notes--slug "Straße, cœur") "straße-cœur"))
  (should (equal (sw-notes--slug "がく 2") "がく-2"))
  (should (equal (sw-notes--slug "!!!") "")))

;;; Finding a file

(defun sw-commands-test--files (program directory)
  "Return the files offered under DIRECTORY, fd being PROGRAM."
  (let ((features (cons 'consult features))
        (consult-fd-args (list program))
        offered)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt files &rest _)
                 (setq offered files)
                 (car files)))
              ((symbol-function 'find-file) #'ignore))
      (sw-find-file-in directory))
    (sort offered #'string<)))

(ert-deftest sw-commands-test-find-file-in ()
  (sw-test-with-temp-dir
    (make-directory "tree/a dir" t)
    (make-directory "tree/.git" t)
    (dolist (file '("tree/one" "tree/a dir/two" "tree/.hidden" "tree/.git/config"))
      (with-temp-file file))
    ;; With find when there is no fd, as on most remote hosts
    (should (equal (sw-commands-test--files "sw-test-missing" "tree")
                   '(".hidden" "a dir/two" "one")))
    ;; What fd lists counts even if it fails on some directory
    (sw-test-with-fake-program "sw-test-fd" "echo \"$1 $2\"; pwd; exit 1"
      (should (equal (sw-commands-test--files "sw-test-fd" "tree")
                     (sort (list "--type f"
                                 (directory-file-name
                                  (file-truename (expand-file-name "tree"))))
                           #'string<))))
    (make-directory "empty")
    (should-error (sw-commands-test--files "sw-test-missing" "empty")
                  :type 'user-error)))

(ert-deftest sw-commands-test-find-file-in-asks-the-host-of-the-directory ()
  (let (listed)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_program &optional remote) (not remote)))
              ((symbol-function 'process-file)
               (lambda (program &rest _)
                 (setq listed (cons program default-directory))
                 (insert "./etc/hosts\n")
                 0)))
      (should (equal (sw-commands-test--files "fd" "/ssh:host:/srv")
                     '("etc/hosts"))))
    (should (equal listed '("find" . "/ssh:host:/srv/")))))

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

;;; Deleting files

(ert-deftest sw-commands-test-deletes-to-the-trash ()
  (sw-test-with-temp-dir
    (let ((trash-directory (expand-file-name "trash"))
          (file (expand-file-name "file.txt")))
      (make-directory trash-directory)
      (write-region "kept" nil file nil 'silent)
      ;; That of the system goes before `trash-directory' where there is one
      (cl-letf (((symbol-function 'y-or-n-p) #'always)
                ((symbol-function 'system-move-file-to-trash) nil))
        (with-current-buffer (find-file-noselect file)
          (sw-delete-this-file)))
      (should-not (get-file-buffer file))
      (should-not (file-exists-p file))
      (should (directory-files-recursively trash-directory "\\`file\\.txt")))))

(provide 'sw-commands-test)
;;; sw-commands-test.el ends here
