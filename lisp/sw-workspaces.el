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
  "Alist mapping workspace names to their buffer lists.
Every workspace has a name of its own, see `sw-workspace--name-new-tab',
so that its entry stays its own whatever buffer it shows.")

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

(defun sw-workspace--name-new-tab (tab)
  "Give TAB, a workspace just opened, a name of its own.
For `tab-bar-tab-post-open-functions'.  A tab without a name would be
named after the buffer it shows, so its buffer list, kept by name,
would follow that buffer from workspace to workspace.  A duplicated
tab, which comes with the name of the original, is renamed too."
  (let ((tabs (funcall tab-bar-tabs-function)))
    (when (or (not (alist-get 'explicit-name tab))
              (seq-some (lambda (other)
                          (and (not (eq other tab))
                               (equal (alist-get 'name other)
                                      (alist-get 'name tab))))
                        tabs))
      (setf (alist-get 'name tab) (sw-workspace--new-name tabs)
            (alist-get 'explicit-name tab) t))))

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

(defun sw-workspace--rename-buffer-list (fn name &optional tab-number)
  "Around advice for `tab-bar-rename-tab' (FN) to NAME.
Keep the buffer list attached to the tab, whose entry is keyed by
name, when TAB-NUMBER or the current tab is renamed.  An empty NAME,
which would name the tab after its buffer, gives it a new name of
its own instead."
  (let ((old (alist-get 'name (if tab-number
                                  (nth (1- tab-number)
                                       (funcall tab-bar-tabs-function))
                                (tab-bar--current-tab))))
        (name (if (string-empty-p name) (sw-workspace--new-name) name)))
    (funcall fn name tab-number)
    (when-let* ((entry (assoc old sw-workspace-buffer-alist)))
      (setcar entry name))))

(advice-add 'tab-bar-rename-tab :around #'sw-workspace--rename-buffer-list)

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
(defun sw-workspace--current-name (&optional frame)
  "Return current workspace name, on FRAME or the selected frame."
  (alist-get 'name (tab-bar--current-tab nil frame)))

(defun sw-workspace--get-buffers ()
  "Return list of buffers for current workspace."
  (alist-get (sw-workspace--current-name) sw-workspace-buffer-alist nil nil #'equal))

(defun sw-workspace--add-buffer (buffer &optional frame)
  "Add BUFFER to the current workspace's buffer list, on FRAME if given."
  (let* ((name (sw-workspace--current-name frame))
         (buffers (alist-get name sw-workspace-buffer-alist nil nil #'equal)))
    (unless (memq buffer buffers)
      (setf (alist-get name sw-workspace-buffer-alist nil nil #'equal)
            (cons buffer buffers)))))

(defun sw-workspace--remove-killed-buffer ()
  "Remove the current buffer from all workspace buffer lists.
Intended for use in `kill-buffer-hook'."
  (let ((buf (current-buffer)))
    (dolist (entry sw-workspace-buffer-alist)
      (setcdr entry (delq buf (cdr entry))))))

(add-hook 'kill-buffer-hook #'sw-workspace--remove-killed-buffer)

(defun sw-workspace--kill-buffers (buffers)
  "Kill BUFFERS, skipping scratch. Return count of killed buffers."
  (let ((count 0))
    (dolist (buf buffers)
      (when (and (buffer-live-p buf)
                 (not (eq buf (get-scratch-buffer-create))))
        (kill-buffer buf)
        (cl-incf count)))
    count))

(defun sw-workspace--shared-p (buffer name)
  "Non-nil if BUFFER is in the list of a workspace other than NAME."
  (seq-some (lambda (entry)
              (and (not (equal (car entry) name))
                   (memq buffer (cdr entry))))
            sw-workspace-buffer-alist))

(defun sw-workspace--own-buffers (name)
  "Return the live buffers of workspace NAME that no other workspace has."
  (seq-remove (lambda (buffer) (sw-workspace--shared-p buffer name))
              (seq-filter #'buffer-live-p
                          (alist-get name sw-workspace-buffer-alist
                                     nil nil #'equal))))

(defun sw-workspace--kill-buffers-on-close (tab &optional _last)
  "Kill buffers associated with workspace TAB, which is being closed.
For `tab-bar-tab-pre-close-functions', so it also runs from
`tab-bar-close-other-tabs'.  A buffer another workspace has too is
left to it."
  (let ((name (alist-get 'name tab)))
    (setq sw-workspace--last-kill-count
          (sw-workspace--kill-buffers (sw-workspace--own-buffers name)))
    (setq sw-workspace-buffer-alist
          (assoc-delete-all name sw-workspace-buffer-alist #'equal))))

(add-hook 'tab-bar-tab-pre-close-functions #'sw-workspace--kill-buffers-on-close)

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

(defun sw-workspace--find-buffer-workspace (buffer)
  "Return workspace name containing BUFFER, or nil if not found.
That is the current one whenever it has BUFFER, others may too."
  (let ((buf (get-buffer buffer)))
    (if (memq buf (sw-workspace--get-buffers))
        (sw-workspace--current-name)
      (cl-loop for (name . buffers) in sw-workspace-buffer-alist
               when (memq buf buffers)
               return name))))

(defun sw-workspace-kill-all-buffers ()
  "Kill all buffers in the current workspace.
Switches to scratch buffer after killing.  A buffer another workspace
has too is only taken out of this one."
  (interactive)
  (let* ((name (sw-workspace--current-name))
         (buffers (sw-workspace--own-buffers name)))
    (when (yes-or-no-p (format "Kill %d buffer(s) in this workspace? " (length buffers)))
      (let ((count (sw-workspace--kill-buffers buffers)))
        (switch-to-buffer (get-scratch-buffer-create))
        (delete-other-windows)
        (setf (alist-get name sw-workspace-buffer-alist nil nil #'equal)
              (list (window-buffer)))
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
      (when-let* ((workspace-name (sw-workspace--find-buffer-workspace buf)))
        (unless (equal workspace-name (sw-workspace--current-name))
          (tab-bar-switch-to-tab workspace-name)))
      (switch-to-buffer buf))))

(provide 'sw-workspaces)
;;; sw-workspaces.el ends here
