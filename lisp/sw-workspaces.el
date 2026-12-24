;;; sw-workspaces.el --- Workspace management -*- lexical-binding: t -*-

;;; Commentary:
;; Workspace management using built-in tab-bar-mode.
;; Inspired by Doom's workspace handling with persp-mode.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sw-user)

(declare-function consult--read "consult" (table &rest options))
(declare-function consult--buffer-state "consult" ())

(defvar sw-workspace-buffer-alist nil
  "Alist mapping the ids of workspaces to their buffer lists.
See `sw-workspace--id'.  Not their names, which are only unique within
a frame.")

(defvar sw-workspace--last-id 0
  "The id last given to a workspace.")

;; Faces for workspace display
(defface sw-workspace-tab-face
  '((t (:inherit default)))
  "Face for inactive workspace tabs."
  :group 'tab-bar)

(defface sw-workspace-tab-selected-face
  '((t (:inherit highlight)))
  "Face for the selected workspace tab."
  :group 'tab-bar)

;; Core functions
(defun sw-workspace--new-id (tab)
  "Give TAB an id that no workspace of any frame has had, return it."
  (setf (alist-get 'sw-id (cdr tab)) (cl-incf sw-workspace--last-id)))

(defun sw-workspace--id (tab)
  "Return the id of TAB, which stays the same whatever its name."
  (or (alist-get 'sw-id tab) (sw-workspace--new-id tab)))

(defun sw-workspace--get-names ()
  "Return list of all workspace names from tab-bar.
Names may be nil for unnamed workspaces."
  (mapcar (lambda (tab) (alist-get 'name tab))
          (funcall tab-bar-tabs-function)))

(defun sw-workspace--generated-name-p (name)
  "Non-nil if NAME is one `sw-workspace--new-name' made up."
  (and name (string-match-p "\\`#[0-9]+\\'" name)))

(defun sw-workspace--new-name (&optional tabs)
  "Return a name no workspace of TABS has, #1, #2 and so on.
TABS defaults to the tabs of the selected frame."
  (let ((names (mapcar (lambda (tab) (alist-get 'name tab))
                       (or tabs (funcall tab-bar-tabs-function))))
        (number 1))
    (while (member (format "#%d" number) names)
      (setq number (1+ number)))
    (format "#%d" number)))

(defun sw-workspace--name-among (tab tabs)
  "Give TAB a name of its own among TABS, unless it has one."
  (when (or (not (alist-get 'explicit-name tab))
            (seq-some (lambda (other)
                        (and (not (eq other tab))
                             (equal (alist-get 'name other)
                                    (alist-get 'name tab))))
                      tabs))
    (setf (alist-get 'name tab) (sw-workspace--new-name tabs)
          (alist-get 'explicit-name tab) t)))

(defun sw-workspace--name-new-tab (tab)
  "Give TAB, a workspace just opened, an id and a name of its own.
For `tab-bar-tab-post-open-functions'.  A tab without a name would be
named after whichever buffer it shows.  A duplicated tab, which comes
with the name of the original, is renamed too."
  (sw-workspace--new-id tab)
  (sw-workspace--name-among tab (funcall tab-bar-tabs-function)))

(defun sw-workspace--format-tab (index name is-current)
  "Format a single tab for echo area display.
INDEX is the 0-based tab position, NAME is the workspace name (may be nil),
and IS-CURRENT indicates if this is the active workspace.  A name made
up by `sw-workspace--new-name' is left out, the position is enough."
  (let* ((num (1+ index))
         (has-name (and name (not (string-empty-p name))
                        (not (sw-workspace--generated-name-p name))))
         (label (if has-name (format "[%d] %s" num name) (number-to-string num)))
         (text (if is-current (format "(%s) " label) (format " %s  " label)))
         (face (if is-current 'sw-workspace-tab-selected-face 'sw-workspace-tab-face)))
    (propertize text 'face face)))

(defun sw-workspace--tabline ()
  "Return formatted workspace tabline for echo area display.
Wraps to multiple lines when tabs exceed the frame width."
  (let* ((tabs (funcall tab-bar-tabs-function))
         (current-index (tab-bar--current-tab-index tabs))
         (max-width (frame-width))
         (line-len 0)
         parts)
    (cl-loop for tab in tabs
             for idx from 0
             do (let* ((segment (sw-workspace--format-tab
                                 idx
                                 (alist-get 'name tab)
                                 (eq idx current-index)))
                       (seg-len (length segment)))
                  (when (and (> line-len 0)
                             (> (+ line-len seg-len) max-width))
                    (push "\n" parts)
                    (setq line-len 0))
                  (push segment parts)
                  (cl-incf line-len seg-len)))
    (apply #'concat (nreverse parts))))

;; Interactive commands
(defun sw-workspace-display ()
  "Display workspaces in the echo area."
  (interactive)
  (let (message-log-max)
    (message "%s" (sw-workspace--tabline))))

(defun sw-workspace-new ()
  "Create a new blank workspace.
Starts with only scratch buffer, single window, rooted at home directory."
  (interactive)
  (let ((tab-bar-new-tab-choice #'get-scratch-buffer-create))
    (tab-bar-new-tab)
    (delete-other-windows)
    (switch-to-buffer (get-scratch-buffer-create))))

(defun sw-workspace--of-directory (dir name)
  "Return the name of the workspace opened for DIR, or nil if there is none.
One called NAME that was opened for no directory, but named by hand,
is taken for it."
  (let ((tabs (funcall tab-bar-tabs-function)))
    (alist-get 'name
               (or (seq-find (lambda (tab)
                               (equal (alist-get 'sw-directory tab) dir))
                             tabs)
                   (seq-find (lambda (tab)
                               (and (equal (alist-get 'name tab) name)
                                    (not (alist-get 'sw-directory tab))))
                             tabs)))))

(defun sw-workspace--unused-name (dir name)
  "Return NAME for a new workspace of DIR, one no other workspace has.
As many of the parents of DIR as it takes go ahead of NAME."
  (let ((names (sw-workspace--get-names))
        (parents (cdr (nreverse (split-string dir "/" t)))))
    (while (and parents (member name names))
      (setq name (concat (pop parents) "/" name)))
    (if (member name names) (sw-workspace--new-name) name)))

(defun sw-workspace--open-directory (dir name)
  "Switch to the workspace of DIR, return non-nil if it is a new one.
A new one is called NAME, see `sw-workspace--unused-name'.  Its tab
keeps DIR, so that a directory of the same name is not taken for it."
  (let* ((dir (file-name-as-directory (expand-file-name dir)))
         (existing (sw-workspace--of-directory dir name)))
    (if existing
        (tab-bar-switch-to-tab existing)
      (let ((name (sw-workspace--unused-name dir name))
            (tab-bar-new-tab-choice #'get-scratch-buffer-create))
        (tab-bar-new-tab)
        (tab-bar-rename-tab name)
        (delete-other-windows)))
    (setf (alist-get 'sw-directory (cdr (tab-bar--current-tab-find))) dir)
    (not existing)))

(defun sw-workspace-switch-to-project ()
  "Switch project, opening it in a dedicated workspace.
If a workspace for the project already exists, switch to it."
  (interactive)
  (let* ((dir (project-prompt-project-dir))
         (name (file-name-nondirectory (directory-file-name dir))))
    (when (sw-workspace--open-directory dir name)
      (let* ((pr (project-current nil dir))
             (default-directory (if pr (project-root pr) dir)))
        (project-find-file)))))

(defun sw-workspace-find-in-directory (dir name)
  "Find file in DIR, switching to or creating workspace NAME."
  (sw-workspace--open-directory dir name)
  (let ((default-directory dir))
    (project-find-file)))

(defun sw-workspace-start-over ()
  "Close every workspace but the current one, which becomes main.
Their buffers are left alone, and main is that of no project."
  ;; Closing a workspace kills the buffers listed as its own
  (setq sw-workspace-buffer-alist nil)
  (tab-bar-close-other-tabs)
  (tab-bar-rename-tab "main")
  (setf (alist-get 'sw-directory (cdr (tab-bar--current-tab-find)) nil t)
        nil))

(defun sw-workspace-find-dotfiles ()
  "Find file in dotfiles directory, with dedicated workspace."
  (interactive)
  (sw-workspace-find-in-directory sw-dotfiles-directory "dotfiles"))

(defun sw-workspace-find-emacs-config ()
  "Find file in Emacs config directory, with dedicated workspace."
  (interactive)
  (sw-workspace-find-in-directory user-emacs-directory ".emacs.d"))

(defvar sw-workspace--moving nil
  "The id of the workspace that is moving to another frame, if one is.")

;; Display after workspace operations
(defvar sw-workspace--last-kill-count nil
  "Temporary storage for buffer kill count during workspace close.")

(defun sw-workspace--display-after (&rest _)
  "Display workspaces after tab operations."
  (sw-workspace-display))

(defun sw-workspace--display-after-close (&rest _)
  "Display workspaces after closing, including buffer kill count."
  (let ((count sw-workspace--last-kill-count))
    (setq sw-workspace--last-kill-count nil)
    (let (message-log-max)
      (message "%s | Closed workspace, killed %d buffer(s)"
               (sw-workspace--tabline) (or count 0)))))

;; Open and select have native hooks, rename and close do not
(add-hook 'tab-bar-tab-post-open-functions #'sw-workspace--display-after)
(add-hook 'tab-bar-tab-post-open-functions #'sw-workspace--name-new-tab -50)
(add-hook 'tab-bar-tab-post-select-functions #'sw-workspace--display-after)
(advice-add 'tab-bar-rename-tab :after #'sw-workspace--display-after)
(advice-add 'tab-bar-close-tab :after #'sw-workspace--display-after-close)

(defun sw-workspace--name-if-empty (args)
  "Return ARGS, those of `tab-bar-rename-tab', with a name if it is empty.
The tab would else be named after whichever buffer it shows."
  (if (string-empty-p (car args))
      (cons (sw-workspace--new-name) (cdr args))
    args))

(advice-add 'tab-bar-rename-tab :filter-args #'sw-workspace--name-if-empty)

;; Tab-bar configuration
;; Hide the built-in tab bar, we display workspaces in the echo area
(setq tab-bar-show nil
      tab-bar-new-tab-choice #'get-scratch-buffer-create)
(tab-bar-mode 1)

;; Name the initial workspace "main" and show workspaces on startup
(add-hook 'emacs-startup-hook
          (lambda ()
            (tab-bar-rename-tab "main")
            (sw-workspace-display)))

;; Buffer tracking per workspace
(defun sw-workspace--current-name ()
  "Return the name of the current workspace."
  (alist-get 'name (tab-bar--current-tab)))

(defun sw-workspace--current-id (&optional frame)
  "Return the id of the current workspace, on FRAME or the selected frame."
  (sw-workspace--id (tab-bar--current-tab-find nil frame)))

(defun sw-workspace--get-buffers ()
  "Return list of buffers for current workspace."
  (alist-get (sw-workspace--current-id) sw-workspace-buffer-alist))

(defun sw-workspace--add-buffer (buffer &optional frame)
  "Add BUFFER to the current workspace's buffer list, on FRAME if given."
  (cl-pushnew buffer (alist-get (sw-workspace--current-id frame)
                                sw-workspace-buffer-alist)))

(defun sw-workspace--remove-killed-buffer ()
  "Remove the current buffer from all workspace buffer lists.
Intended for use in `kill-buffer-hook'."
  (let ((buf (current-buffer)))
    (dolist (entry sw-workspace-buffer-alist)
      (setcdr entry (delq buf (cdr entry))))))

(add-hook 'kill-buffer-hook #'sw-workspace--remove-killed-buffer)

(defun sw-workspace--kill-buffers (buffers)
  "Kill BUFFERS, skipping scratch. Return count of killed buffers.
Those that refuse, unsaved ones or Claude sessions, are not counted."
  (seq-count (lambda (buf)
               (and (buffer-live-p buf)
                    (not (eq buf (get-scratch-buffer-create)))
                    (kill-buffer buf)))
             buffers))

(defun sw-workspace--shared-p (buffer id)
  "Non-nil if BUFFER is in the list of a workspace other than that of ID."
  (seq-some (lambda (entry)
              (and (not (eq (car entry) id))
                   (memq buffer (cdr entry))))
            sw-workspace-buffer-alist))

(defun sw-workspace--own-buffers (id)
  "Return the live buffers of the workspace of ID that no other one has."
  (seq-remove (lambda (buffer) (sw-workspace--shared-p buffer id))
              (seq-filter #'buffer-live-p
                          (alist-get id sw-workspace-buffer-alist))))

(defun sw-workspace--kill-buffers-on-close (tab &optional _last)
  "Kill buffers associated with workspace TAB, which is being closed.
For `tab-bar-tab-pre-close-functions', so it also runs from
`tab-bar-close-other-tabs'.  A buffer another workspace has too, on any
frame, is left to it, and all are when TAB only moves to another frame."
  (let ((id (sw-workspace--id tab)))
    (unless (eq id sw-workspace--moving)
      (setq sw-workspace--last-kill-count
            (sw-workspace--kill-buffers (sw-workspace--own-buffers id)))
      (setq sw-workspace-buffer-alist
            (assq-delete-all id sw-workspace-buffer-alist)))))

(add-hook 'tab-bar-tab-pre-close-functions #'sw-workspace--kill-buffers-on-close)

(defun sw-workspace--forget-deleted (&rest _)
  "Drop the buffer lists of the workspaces that no frame has any more.
Their buffers would else count as shared with them.  For
`after-delete-frame-functions': the tabs of a frame cannot be read by
then, nor can those of a terminal frame in `delete-frame-functions'."
  (let ((ids (mapcan (lambda (frame)
                       (mapcar (lambda (tab) (alist-get 'sw-id tab))
                               (frame-parameter frame 'tabs)))
                     (frame-list))))
    (setq sw-workspace-buffer-alist
          (seq-filter (lambda (entry)
                        (memq (car entry) (cons sw-workspace--moving ids)))
                      sw-workspace-buffer-alist))))

(add-hook 'after-delete-frame-functions #'sw-workspace--forget-deleted)

(defun sw-workspace--move (fn &optional arg from-frame from-number &rest to)
  "Around advice for `tab-bar-move-tab-to-frame' (FN), keep the buffers.
ARG, FROM-FRAME, FROM-NUMBER and TO are its arguments.  It closes the
tab where it was, and the frame too when it had no other, before the
tab is on the other frame.  A name that frame has already is changed."
  (let* ((tabs (funcall tab-bar-tabs-function from-frame))
         (id (sw-workspace--id (if from-number
                                   (nth (1- from-number) tabs)
                                 (tab-bar--current-tab-find tabs)))))
    (let ((sw-workspace--moving id))
      (apply fn arg from-frame from-number to))
    (dolist (frame (frame-list))
      (let ((tabs (frame-parameter frame 'tabs)))
        (when-let* ((tab (seq-find (lambda (tab) (eq (alist-get 'sw-id tab) id))
                                   tabs)))
          (sw-workspace--name-among tab tabs))))))

(advice-add 'tab-bar-move-tab-to-frame :around #'sw-workspace--move)

(defun sw-workspace--track-buffer (frame)
  "Track the buffers shown in FRAME's windows in its workspace.
Intended for use in `window-buffer-change-functions', which passes
the frame, so every window is checked rather than only the
selected one, catching buffers shown via `display-buffer'."
  (dolist (win (window-list frame 'no-mini))
    (sw-workspace--add-buffer (window-buffer win) frame)))

(add-hook 'window-buffer-change-functions #'sw-workspace--track-buffer)

(defun sw-workspace-buffer-list ()
  "Return live buffers for current workspace."
  (seq-filter #'buffer-live-p (sw-workspace--get-buffers)))

(defun sw-workspace--read-buffer (buffers prompt)
  "Select a buffer from BUFFERS with PROMPT and preview."
  (require 'consult)
  (consult--read
   (mapcar #'buffer-name buffers)
   :prompt prompt
   :category 'buffer
   :state (consult--buffer-state)
   :require-match t))

(defun sw-workspace--other-with-buffer (buffer)
  "Return the number of another workspace of this frame that has BUFFER.
Nil when the current one has it, others may too, or when none does."
  (let ((buf (get-buffer buffer)))
    (unless (memq buf (sw-workspace--get-buffers))
      (cl-loop for tab in (funcall tab-bar-tabs-function)
               for number from 1
               when (memq buf (alist-get (sw-workspace--id tab)
                                         sw-workspace-buffer-alist))
               return number))))

(defun sw-workspace-kill-all-buffers ()
  "Kill all buffers in the current workspace.
Switches to scratch buffer after killing.  A buffer another workspace
has too is only taken out of this one, one that refuses stays in it."
  (interactive)
  (let* ((id (sw-workspace--current-id))
         (buffers (sw-workspace--own-buffers id)))
    (when (yes-or-no-p (format "Kill %d buffer(s) in this workspace? " (length buffers)))
      (let ((count (sw-workspace--kill-buffers buffers)))
        (switch-to-buffer (get-scratch-buffer-create))
        (delete-other-windows)
        (setf (alist-get id sw-workspace-buffer-alist)
              (cl-adjoin (window-buffer) (seq-filter #'buffer-live-p buffers)))
        (message "Killed %d buffer(s)" count)))))

(defun sw-workspace-switch-buffer ()
  "Switch to a buffer in the current workspace with preview."
  (interactive)
  (let ((workspace-buffers (sw-workspace-buffer-list)))
    (if workspace-buffers
        (when-let* ((buf (sw-workspace--read-buffer workspace-buffers
                                                   "Switch to buffer: ")))
          (switch-to-buffer buf))
      (call-interactively #'consult-buffer))))

(defun sw-switch-buffer-global ()
  "Switch to any buffer, switching workspace if needed."
  (interactive)
  (let* ((all-buffers (cl-remove-if
                       (lambda (b) (string-prefix-p " " (buffer-name b)))
                       (buffer-list)))
         (buf (sw-workspace--read-buffer all-buffers "Switch to buffer (global): ")))
    (when buf
      (when-let* ((number (sw-workspace--other-with-buffer buf)))
        (tab-bar-select-tab number))
      (switch-to-buffer buf))))

(provide 'sw-workspaces)
;;; sw-workspaces.el ends here
