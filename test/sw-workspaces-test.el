;;; sw-workspaces-test.el --- Tests of sw-workspaces -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  Each test starts from one workspace, main,
;; on the frame of the batch Emacs.  Redisplay does not run in batch,
;; nor `window-buffer-change-functions' with it, so the tests track a
;; buffer they show themselves, as that hook would.

;;; Code:

(require 'ert)
(require 'cl-lib)
;; Loaded later it would define again what the tests replace of it
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'sw-workspaces)

(defconst sw-workspaces-test--buffer-prefix "sw-workspaces-test-"
  "The start of the names of the buffers of the tests.")

(defun sw-workspaces-test--show (name)
  "Show the buffer NAME of the tests, in the current workspace."
  (let ((buffer (get-buffer-create
                 (concat sw-workspaces-test--buffer-prefix name))))
    (switch-to-buffer buffer)
    (sw-workspace--track-buffer (selected-frame))
    buffer))

(defun sw-workspaces-test--buffers (name)
  "Return the names of the buffers of the tests in workspace NAME.
Without their prefix, and leaving out the other buffers, *scratch*."
  (let ((tab (seq-find (lambda (tab) (equal (alist-get 'name tab) name))
                       (tab-bar-tabs)))
        names)
    (dolist (buffer (alist-get (sw-workspace--id tab) sw-workspace-buffer-alist))
      (when (and (buffer-live-p buffer)
                 (string-prefix-p sw-workspaces-test--buffer-prefix
                                  (buffer-name buffer)))
        (push (string-remove-prefix sw-workspaces-test--buffer-prefix
                                    (buffer-name buffer))
              names)))
    (sort names #'string<)))

(defun sw-workspaces-test--call-in-main (fn)
  "Call FN with one workspace, main, and no buffers tracked."
  (let ((sw-workspace-buffer-alist nil)
        (inhibit-message t))
    (set-frame-parameter nil 'tabs nil)
    (unwind-protect
        (progn
          (tab-bar-tabs)
          (tab-bar-rename-tab "main")
          (funcall fn))
      (set-frame-parameter nil 'tabs nil)
      (dolist (buffer (buffer-list))
        (when (string-prefix-p sw-workspaces-test--buffer-prefix
                               (buffer-name buffer))
          (kill-buffer buffer))))))

(defmacro sw-workspaces-test--in-main (&rest body)
  "Run BODY with one workspace, main, and no buffers tracked."
  (declare (indent 0) (debug t))
  `(sw-workspaces-test--call-in-main (lambda () ,@body)))

(ert-deftest sw-workspaces-test-new-workspaces-have-names ()
  (sw-workspaces-test--in-main
    (sw-workspace-new)
    (should (equal (sw-workspace--current-name) "#1"))
    ;; Not the name of the buffer it shows
    (sw-workspaces-test--show "a")
    (should (equal (sw-workspace--current-name) "#1"))
    (sw-workspace-new)
    (should (equal (sw-workspace--get-names) '("main" "#1" "#2")))
    (should (alist-get 'explicit-name (tab-bar--current-tab)))
    ;; A name freed is given again
    (tab-bar-close-tab-by-name "#1")
    (sw-workspace-new)
    (should (equal (sw-workspace--current-name) "#1"))))

(ert-deftest sw-workspaces-test-duplicate-has-a-name-of-its-own ()
  (sw-workspaces-test--in-main
    (tab-bar-duplicate-tab)
    (should (equal (sw-workspace--get-names) '("main" "#1")))))

(ert-deftest sw-workspaces-test-buffers-stay-with-their-workspace ()
  (sw-workspaces-test--in-main
    (sw-workspaces-test--show "a")
    (sw-workspace-new)
    (sw-workspaces-test--show "b")
    (sw-workspaces-test--show "c")
    (should (equal (sw-workspaces-test--buffers "main") '("a")))
    (should (equal (sw-workspaces-test--buffers "#1") '("b" "c")))
    (should (length= sw-workspace-buffer-alist 2))))

(ert-deftest sw-workspaces-test-close-spares-shared-buffers ()
  (sw-workspaces-test--in-main
    (let ((shared (sw-workspaces-test--show "shared")))
      (sw-workspace-new)
      (sw-workspaces-test--show "shared")
      (let ((own (sw-workspaces-test--show "own")))
        (tab-bar-close-tab)
        (should-not (buffer-live-p own))
        (should (buffer-live-p shared))
        (should (equal (sw-workspace--get-names) '("main")))
        (should (length= sw-workspace-buffer-alist 1))
        (should (equal (sw-workspaces-test--buffers "main") '("shared")))))))

(ert-deftest sw-workspaces-test-close-spares-other-frames ()
  (sw-workspaces-test--in-main
    (sw-workspace-new)
    (let ((there (sw-workspaces-test--show "there"))
          (tabs (frame-parameter nil 'tabs)))
      ;; Batch has one frame, without its tabs it stands for a second one
      (set-frame-parameter nil 'tabs nil)
      (tab-bar-tabs)
      (should (equal (sw-workspace--get-names) '("#1")))
      (let ((here (sw-workspaces-test--show "here")))
        (sw-workspace-new)
        (tab-bar-close-tab-by-name "#1")
        (should-not (buffer-live-p here)))
      ;; Its workspace has the name of the one that was closed
      (should (buffer-live-p there))
      (set-frame-parameter nil 'tabs tabs)
      (should (equal (sw-workspaces-test--buffers "#1") '("there"))))))

(ert-deftest sw-workspaces-test-move-keeps-buffers ()
  (sw-workspaces-test--in-main
    (sw-workspace-new)
    (let ((buffer (sw-workspaces-test--show "a"))
          (moved (sw-workspace--current-id)))
      ;; Batch has no other frame to move it to, but it is closed on this one
      (sw-workspace--move
       (lambda (&rest _)
         (tab-bar-close-tab)
         ;; As when the frame goes with its last workspace
         (sw-workspace--forget-deleted)))
      (should (buffer-live-p buffer))
      (should (equal (alist-get moved sw-workspace-buffer-alist)
                     (list buffer))))))

(ert-deftest sw-workspaces-test-moved-workspace-has-a-name-of-its-own ()
  (sw-workspaces-test--in-main
    (sw-workspace-new)
    ;; The other frame had a #1 too
    (sw-workspace--move
     (lambda (&rest _)
       (setf (alist-get 'name (car (tab-bar-tabs))) "#1")))
    (should (equal (sw-workspace--get-names) '("#1" "#2")))))

(ert-deftest sw-workspaces-test-deleted-frame-shares-nothing ()
  (sw-workspaces-test--in-main
    (let ((buffer (sw-workspaces-test--show "a")))
      ;; What a workspace of a frame that is gone leaves
      (push (list (1+ sw-workspace--last-id) buffer) sw-workspace-buffer-alist)
      (should-not (sw-workspace--own-buffers (sw-workspace--current-id)))
      (sw-workspace--forget-deleted)
      (should (equal (sw-workspace--own-buffers (sw-workspace--current-id))
                     (list buffer))))))

(ert-deftest sw-workspaces-test-rename-keeps-buffers ()
  (sw-workspaces-test--in-main
    (sw-workspace-new)
    (sw-workspaces-test--show "b")
    (tab-bar-rename-tab "project")
    (should (equal (sw-workspace--current-name) "project"))
    (should (equal (sw-workspaces-test--buffers "project") '("b")))
    ;; An empty name, which would follow the buffer, gives a new one
    (tab-bar-rename-tab "")
    (should (equal (sw-workspace--current-name) "#1"))
    (should (alist-get 'explicit-name (tab-bar--current-tab)))
    (should (equal (sw-workspaces-test--buffers "#1") '("b")))))

(ert-deftest sw-workspaces-test-kill-all-spares-shared-buffers ()
  (sw-workspaces-test--in-main
    (let ((shared (sw-workspaces-test--show "shared")))
      (sw-workspace-new)
      (sw-workspaces-test--show "shared")
      (let ((own (list (sw-workspaces-test--show "b")
                       (sw-workspaces-test--show "c")))
            (asked nil))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (setq asked prompt) t)))
          (sw-workspace-kill-all-buffers))
        (should (equal asked "Kill 2 buffer(s) in this workspace? "))
        (should-not (seq-some #'buffer-live-p own))
        (should (buffer-live-p shared))
        ;; Out of this workspace, still in main
        (should-not (sw-workspaces-test--buffers "#1"))
        (should (equal (sw-workspaces-test--buffers "main") '("shared")))))))

(ert-deftest sw-workspaces-test-kill-all-keeps-those-that-refuse ()
  (sw-workspaces-test--in-main
    (sw-workspaces-test--show "a")
    (with-current-buffer (sw-workspaces-test--show "refuses")
      (add-hook 'kill-buffer-query-functions #'ignore nil t))
    (let (said)
      (cl-letf (((symbol-function 'yes-or-no-p) #'always)
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (setq said (apply #'format format args)))))
        (sw-workspace-kill-all-buffers))
      (should (equal said "Killed 1 buffer(s)")))
    (should (equal (sw-workspaces-test--buffers "main") '("refuses")))
    (with-current-buffer (concat sw-workspaces-test--buffer-prefix "refuses")
      (remove-hook 'kill-buffer-query-functions #'ignore t))))

(defun sw-workspaces-test--switch-globally (name)
  "Pick the buffer NAME of the tests among those of all workspaces.
Return the workspace and the buffer this leads to."
  (cl-letf (((symbol-function 'sw-workspace--read-buffer)
             (lambda (buffers _prompt)
               (seq-find (lambda (buffer)
                           (equal buffer (concat sw-workspaces-test--buffer-prefix
                                                 name)))
                         (mapcar #'buffer-name buffers)))))
    (sw-switch-buffer-global))
  (list (sw-workspace--current-name)
        (string-remove-prefix sw-workspaces-test--buffer-prefix
                              (buffer-name (window-buffer)))))

(ert-deftest sw-workspaces-test-switch-buffer-global ()
  (sw-workspaces-test--in-main
    (sw-workspaces-test--show "a")
    (sw-workspaces-test--show "shared")
    (sw-workspace-new)
    (sw-workspaces-test--show "shared")
    (sw-workspaces-test--show "b")
    ;; Goes to the workspace of the buffer
    (should (equal (sw-workspaces-test--switch-globally "a") '("main" "a")))
    (should (equal (sw-workspaces-test--switch-globally "b") '("#1" "b")))
    ;; Stays in this one when it has the buffer, whichever it is
    (should (equal (sw-workspaces-test--switch-globally "shared")
                   '("#1" "shared")))
    (tab-bar-switch-to-tab "main")
    (should (equal (sw-workspaces-test--switch-globally "shared")
                   '("main" "shared")))
    ;; One that no workspace has is shown in this one
    (get-buffer-create (concat sw-workspaces-test--buffer-prefix "none"))
    (should (equal (sw-workspaces-test--switch-globally "none")
                   '("main" "none")))))

;;; Projects

(defun sw-workspaces-test--open-project (dir)
  "Switch to the project in DIR, return its workspace.
In a list, with the directory a file was asked for in, if it was."
  (let (asked)
    (cl-letf (((symbol-function 'project-prompt-project-dir)
               (lambda (&rest _) dir))
              ((symbol-function 'project-find-file)
               (lambda (&rest _) (interactive) (setq asked default-directory))))
      (sw-workspace-switch-to-project))
    (cons (sw-workspace--current-name) (and asked (list asked)))))

(ert-deftest sw-workspaces-test-project-has-one-workspace ()
  (sw-workspaces-test--in-main
    (should (equal (sw-workspaces-test--open-project "/nowhere/a/api/")
                   '("api" "/nowhere/a/api/")))
    (tab-bar-switch-to-tab "main")
    ;; However its directory is written
    (should (equal (sw-workspaces-test--open-project "/nowhere/a/api")
                   '("api")))
    (should (equal (sw-workspace--get-names) '("main" "api")))
    ;; Also once it has another name
    (tab-bar-rename-tab "backend")
    (tab-bar-switch-to-tab "main")
    (should (equal (sw-workspaces-test--open-project "/nowhere/a/api/")
                   '("backend")))
    ;; Not once it is closed
    (tab-bar-close-tab)
    (should (equal (sw-workspaces-test--open-project "/nowhere/a/api/")
                   '("api" "/nowhere/a/api/")))))

(ert-deftest sw-workspaces-test-projects-of-the-same-name ()
  (sw-workspaces-test--in-main
    (dolist (case '(("/nowhere/a/api/" . "api")
                    ("/nowhere/b/api/" . "b/api")
                    ("/elsewhere/b/api/" . "elsewhere/b/api")))
      (should (equal (sw-workspaces-test--open-project (car case))
                     (list (cdr case) (car case)))))
    ;; Each is found again
    (should (equal (sw-workspaces-test--open-project "/nowhere/a/api/")
                   '("api")))
    (should (equal (sw-workspaces-test--open-project "/nowhere/b/api/")
                   '("b/api")))))

(ert-deftest sw-workspaces-test-workspace-named-by-hand ()
  ;; The first project of that name takes it
  (sw-workspaces-test--in-main
    (sw-workspace-new)
    (tab-bar-rename-tab "api")
    (should (equal (sw-workspaces-test--open-project "/nowhere/a/api/")
                   '("api")))
    (should (equal (sw-workspaces-test--open-project "/nowhere/b/api/")
                   '("b/api" "/nowhere/b/api/")))))

(ert-deftest sw-workspaces-test-start-over ()
  (sw-workspaces-test--in-main
    (let ((other (sw-workspaces-test--show "other")))
      (sw-workspaces-test--open-project "/nowhere/a/api/")
      (sw-workspace-start-over)
      (should (equal (sw-workspace--get-names) '("main")))
      (should (buffer-live-p other))
      ;; What is left is not the workspace of the project any more
      (should (equal (sw-workspaces-test--open-project "/nowhere/a/api/")
                     '("api" "/nowhere/a/api/"))))))

(ert-deftest sw-workspaces-test-find-in-directory ()
  (sw-workspaces-test--in-main
    (let (asked)
      (cl-letf (((symbol-function 'project-find-file)
                 (lambda (&rest _) (interactive) (push default-directory asked))))
        (sw-workspace-find-in-directory "/nowhere/dotfiles/" "dotfiles")
        (tab-bar-switch-to-tab "main")
        (sw-workspace-find-in-directory "/nowhere/dotfiles/" "dotfiles"))
      ;; A file is asked for each time
      (should (equal asked '("/nowhere/dotfiles/" "/nowhere/dotfiles/")))
      (should (equal (sw-workspace--current-name) "dotfiles"))
      (should (equal (sw-workspace--get-names) '("main" "dotfiles"))))))

(ert-deftest sw-workspaces-test-tabline-leaves-out-made-up-names ()
  (should (equal (substring-no-properties
                  (sw-workspace--format-tab 1 "#3" nil))
                 " 2  "))
  (should (equal (substring-no-properties
                  (sw-workspace--format-tab 1 "project" t))
                 "([2] project) ")))

(provide 'sw-workspaces-test)
;;; sw-workspaces-test.el ends here
