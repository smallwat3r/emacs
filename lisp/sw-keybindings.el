;;; sw-keybindings.el --- Keybindings -*- lexical-binding: t -*-

;;; Commentary:
;; Global and mode-specific keybindings.

;;; Code:

(require 'sw-commands)

;; Commands of the modules init.el loads before this one
(declare-function sw-eat-backward-kill-word "sw-eat" ())
(declare-function sw-eat-interrupt "sw-eat" ())
(declare-function sw-eat-passthrough-toggle "sw-eat" ())
(declare-function sw-eat-yank "sw-eat" ())
(declare-function sw-eat-zsh-history-pick "sw-eat" ())
(declare-function sw-format-region "sw-programming" ())
(declare-function sw-highlight-symbol-at-point "sw-evil" ())
(declare-function sw-search-next "sw-evil" ())
(declare-function sw-search-previous "sw-evil" ())

;;; Which-key for discoverability

(use-package which-key
  :ensure nil
  :hook (sw-first-input . which-key-mode)
  :custom
  (which-key-idle-delay 0.3)
  (which-key-idle-secondary-delay 0.05)
  (which-key-separator "  ")
  (which-key-add-column-padding 2)
  (which-key-max-display-columns 4)
  (which-key-sort-order 'which-key-key-order)
  :config
  (set-face-attribute
   'which-key-key-face nil :weight 'bold))

;;; Leader key infrastructure

(defvar sw-leader-map (make-sparse-keymap)
  "Keymap for SPC leader bindings.")

(define-minor-mode sw-leader-mode
  "Global minor mode providing SPC as leader key."
  :global t :lighter nil :group 'convenience
  :keymap (make-sparse-keymap))

(sw-leader-mode 1)

(evil-define-key* '(normal visual motion) sw-leader-mode-map
  (kbd "SPC") sw-leader-map)
(global-set-key (kbd "C-SPC") sw-leader-map)

(defvar sw-local-leader-alist nil
  "Alist of (MODE . KEYMAP) for SPC m bindings.")

(defun sw-local-leader-keymap ()
  "Return the local leader keymap for the current major mode.
Composes custom SPC m bindings with the mode's C-c keymap
so both are accessible, with custom bindings taking precedence."
  (let ((custom (or (alist-get major-mode sw-local-leader-alist)
                    (cl-loop for (m . km) in sw-local-leader-alist
                             when (derived-mode-p m) return km)))
        (mode-cc (when-let* ((local (current-local-map)))
                   (lookup-key local (kbd "C-c")))))
    (cond
     ((and custom (keymapp mode-cc))
      (make-composed-keymap custom mode-cc))
     (custom custom)
     ((keymapp mode-cc) mode-cc))))

(defun sw-define-keys (keymap bindings)
  "Define BINDINGS in KEYMAP with which-key labels.
BINDINGS is a list of (KEY DEF LABEL) entries.
DEF is a command or nil (prefix-only label)."
  (let (wk-args)
    (dolist (b bindings)
      (pcase-let ((`(,key ,def ,label) b))
        (when def
          (define-key keymap (kbd key) def))
        (when label
          (push key wk-args)
          (push label wk-args))))
    (when wk-args
      (apply #'which-key-add-keymap-based-replacements
             keymap (nreverse wk-args)))))

;;; Window navigation helper

(defun sw-define-window-nav-keys (prefix label)
  "Define window navigation bindings under PREFIX with LABEL."
  (sw-define-keys sw-leader-map
    `((,prefix nil ,label)
      (,(concat prefix " <left>")
       evil-window-left "Window left")
      (,(concat prefix " <right>")
       evil-window-right "Window right")
      (,(concat prefix " <up>")
       evil-window-up "Window up")
      (,(concat prefix " <down>")
       evil-window-down "Window down")
      (,(concat prefix " y")
       evil-window-left "Window left")
      (,(concat prefix " n")
       evil-window-down "Window down")
      (,(concat prefix " a")
       evil-window-up "Window up")
      (,(concat prefix " e")
       evil-window-right "Window right")
      (,(concat prefix " v")
       sw-split-window-right "Split right")
      (,(concat prefix " s")
       sw-split-window-below "Split below"))))

;;; Minibuffer bindings

(dolist (map (list minibuffer-local-map
                   minibuffer-local-ns-map
                   minibuffer-local-completion-map
                   minibuffer-local-must-match-map))
  (define-key map [escape] #'abort-recursive-edit)
  (define-key map (kbd "C-v") #'yank)
  (define-key map (kbd "C-r") #'evil-paste-from-register))

;;; macOS modifier keys

(when sw-is-mac
  (setq mac-command-modifier      'super
        ns-command-modifier       'super
        mac-option-modifier       'meta
        ns-option-modifier        'meta
        mac-right-option-modifier 'none
        ns-right-option-modifier  'none))

;;; Global editing bindings

(global-set-key (kbd "C-<backspace>") #'sw-backward-kill-word)
(when sw-is-mac
  (global-set-key (kbd "A-<backspace>") #'sw-backward-kill-word))

;;; Text scaling (global)
;; `global-text-scale-adjust' reads the key's final char: =/+ up, - down, 0 reset

(dolist (key '("C-=" "C-+" "C--" "C-0"))
  (global-set-key (kbd key) #'global-text-scale-adjust))

;;; Leader key bindings

(sw-define-keys sw-leader-map
  '(;; Top level
    ("SPC" project-find-file "Find file in project")
    ("1"   sw-show-buffer-path "Show path")
    ("."   find-file "Find file")
    (","   consult-buffer "Switch buffer")
    ("a"   evil-switch-to-windows-last-buffer "Last buffer")
    (":"   execute-extended-command "M-x")
    ("'"   vertico-repeat "Resume last search")
    ("x"   scratch-buffer "Scratch buffer")
    ("RET" bookmark-jump "Jump to bookmark")
    ("u"   universal-argument "Universal arg")

    ;; Buffers
    ("b"   nil "Buffer")
    ("b b" sw-workspace-switch-buffer "Switch buffer")
    ("b B" sw-switch-buffer-global "Switch buffer (all)")
    ("b d" sw-kill-buffer "Kill buffer")
    ("b D" sw-workspace-kill-all-buffers
     "Kill workspace buffers")
    ("b i" ibuffer "Ibuffer")
    ("b l" evil-switch-to-windows-last-buffer "Last buffer")
    ("b m" bookmark-set "Set bookmark")
    ("b M" bookmark-delete "Delete bookmark")
    ("b n" next-buffer "Next buffer")
    ("b p" previous-buffer "Previous buffer")
    ("b r" revert-buffer "Revert buffer")
    ("b s" save-buffer "Save buffer")
    ("b S" evil-write-all "Save all buffers")
    ("b x" scratch-buffer "Scratch buffer")

    ;; Eat terminal
    ("e"   nil "Eat")
    ("e e" sw-eat-here "Eat at root")
    ("e t" sw-eat-show "Show eat at root")
    ("e E" sw-eat-here-current-buffer "Eat at buffer")
    ("e T" sw-eat-show-current-buffer
     "Show eat at buffer")
    ("e k" sw-eat-kill-other "Kill other eat buffers")
    ("e K" sw-eat-kill-all "Kill all eat buffers")

    ;; Files
    ("f"   nil "File")
    ("f f" find-file "Find file")
    ("f F" sw-find-file-here "Find file from here")
    ("f d" dired-jump "Find directory")
    ("f r" consult-recent-file "Recent files")
    ("f s" save-buffer "Save file")
    ("f S" write-file "Save file as")
    ("f u" sw-sudo-edit "Sudo this file")
    ("f D" sw-delete-this-file "Delete this file")
    ("f y" sw-copy-file-path "Yank file path")
    ("f ." sw-workspace-find-dotfiles "Find in dotfiles")
    ("f e" sw-workspace-find-emacs-config
     "Find in .emacs.d")

    ;; Project
    ("p"   nil "Project")
    ("p p" sw-workspace-switch-to-project
     "Switch project")
    ("p f" sw-project-find-file "Find file in project")
    ("p g" sw-consult-ripgrep-project "Grep project")
    ("p d" project-find-dir "Find dir")
    ("p b" project-switch-to-buffer "Project buffer")
    ("p k" project-kill-buffers "Kill project buffers")
    ("p K" sw-kill-all-projects-and-buffers
     "Kill all projects")
    ("p m" sw-project-make "Run make")
    ("p i" sw-project-refresh "Refresh projects")

    ;; Search
    ("s"   nil "Search")
    ("s s" consult-line "Search buffer")
    ("s S" consult-line-multi "Search all buffers")
    ("s p" sw-consult-ripgrep-project "Search project")
    ("s b" sw-consult-line-symbol
     "Search symbol in buffer")
    ("s w" sw-consult-ripgrep-project-symbol
     "Search symbol in project")
    ("s i" consult-imenu "Imenu")
    ("s I" consult-imenu-multi "Imenu all")
    ("s r" consult-ripgrep "Ripgrep")
    ("s f" sw-find-file-here "Find file from here")
    ("s m" consult-mark "Marks")
    ("s o" consult-outline "Outline")

    ;; Code/LSP
    ("c"   nil "Code")
    ("c a" eglot-code-actions "Code actions")
    ("c r" eglot-rename "Rename")
    ("c f" apheleia-format-buffer "Format buffer")
    ("c d" xref-find-definitions "Go to definition")
    ("c D" xref-find-references "Find references")
    ("c i" eglot-find-implementation "Find impl")
    ("c t" eglot-find-typeDefinition "Find type def")
    ("c k" eldoc "Show docs")
    ("c s" consult-eglot-symbols "Find symbol")
    ("c x" consult-flymake "Diagnostics")
    ("c h" highlight-symbol-at-point "Highlight symbol")
    ("c H" sw-unhighlight-all "Clear highlights")

    ;; Git
    ("g"     nil "Git")
    ("g /"   magit-dispatch "Magit dispatch")
    ("g ."   magit-file-dispatch "File dispatch")
    ("g b"   magit-branch-checkout "Switch branch")
    ("g B"   magit-blame-addition "Blame")
    ("g c"   nil "Create")
    ("g c c" magit-commit-create "Commit")
    ("g c f" magit-commit-fixup "Fixup")
    ("g c b" magit-branch-and-checkout "Branch")
    ("g d"   magit-diff-dwim "Diff")
    ("g f"   nil "Find")
    ("g f f" magit-find-file "Find file")
    ("g f c" magit-show-commit "Find commit")
    ("g F"   magit-fetch "Fetch")
    ("g g"   magit-status "Status")
    ("g G"   magit-status-here "Status here")
    ("g l"   nil "List")
    ("g l r" magit-list-repositories "Repositories")
    ("g L"   magit-log-buffer-file "Log file")
    ("g r"   diff-hl-revert-hunk "Revert hunk")
    ("g s"   diff-hl-stage-current-hunk "Stage hunk")
    ("g S"   magit-file-stage "Stage file")
    ("g U"   magit-file-unstage "Unstage file")
    ("g t"   git-timemachine-toggle "Timemachine")
    ("g o"   nil "Open")
    ("g o o" browse-at-remote "Browse remote")
    ("g o y" browse-at-remote-kill "Copy remote URL")
    ("g ["   diff-hl-previous-hunk "Previous hunk")
    ("g ]"   diff-hl-next-hunk "Next hunk")

    ;; Help
    ("h"   nil "Help")
    ("h r" restart-emacs "Restart Emacs")
    ("h f" helpful-callable "Function")
    ("h F" describe-char "Char at point")
    ("h v" helpful-variable "Variable")
    ("h k" helpful-key "Key")
    ("h p" helpful-at-point "At point")
    ("h i" info "Info")
    ("h m" describe-mode "Mode")

    ;; Toggle
    ("t"   nil "Toggle")
    ("t t" toggle-truncate-lines "Truncate lines")
    ("t v" visual-line-mode "Visual line mode")
    ("t n" display-line-numbers-mode "Line numbers")
    ("t w" whitespace-mode "Whitespace")
    ("t c" sw-center-mode "Center mode")
    ("t f" load-theme "Load theme")
    ("t a" warm-mode "Warm mode")

    ;; Workspaces (tab-bar)
    ("TAB"     nil "Workspace")
    ("TAB TAB" sw-workspace-display
     "Display workspaces")
    ("TAB ." tab-bar-switch-to-tab "Switch workspace")
    ("TAB n" sw-workspace-new "New workspace")
    ("TAB d" tab-bar-close-tab "Close workspace")
    ("TAB r" tab-bar-rename-tab "Rename workspace")
    ("TAB ]" tab-bar-switch-to-next-tab
     "Next workspace")
    ("TAB [" tab-bar-switch-to-prev-tab
     "Prev workspace")
    ;; `tab-bar-select-tab' reads the workspace number from the digit key
    ("TAB 1" tab-bar-select-tab "Workspace 1")
    ("TAB 2" tab-bar-select-tab "Workspace 2")
    ("TAB 3" tab-bar-select-tab "Workspace 3")
    ("TAB 4" tab-bar-select-tab "Workspace 4")
    ("TAB 5" tab-bar-select-tab "Workspace 5")
    ("TAB 6" tab-bar-select-tab "Workspace 6")
    ("TAB 7" tab-bar-select-tab "Workspace 7")
    ("TAB 8" tab-bar-select-tab "Workspace 8")
    ("TAB 9" tab-bar-select-tab "Workspace 9")

    ;; Window (unique bindings, navigation via function below)
    ("w"   nil "Window")
    ("w w" other-window "Other window")
    ("w d" delete-window "Delete window")
    ("w D" delete-other-windows "Delete others")
    ("w =" balance-windows "Balance")
    ("w m" maximize-window "Maximize")

    ;; Open/Apps
    ("o"   nil "Open")
    ("o 1" sw-terminal-here "External terminal")
    ("o ." sw-tramp-connect "TRAMP SSH")
    ("o s" sw-ssh-external "SSH external term")
    ("o d" dired-jump "Dired")
    ("o p" pass "Pass")
    ("o f" sw-open-in-file-manager "File manager")
    ("o l" browse-url-at-point "Open URL")

    ;; Tailscale
    ("T"   nil "Tailscale")
    ("T s" sw-tailscale-switch "Switch account")
    ("T S" sw-tailscale-status "Status")
    ("T c" sw-tailscale-ssh "SSH to device")
    ("T e" sw-tailscale-exit-node "Exit node")
    ("T u" sw-tailscale-up "Up")
    ("T d" sw-tailscale-down "Down")

    ;; IVPN
    ("v"   nil "IVPN")
    ("v c" sw-ivpn-connect "Connect to server")
    ("v l" sw-ivpn-connect-last "Connect last")
    ("v d" sw-ivpn-disconnect "Disconnect")
    ("v S" sw-ivpn-status "Status")

    ;; AI/LSP
    ("r"   nil "AI/LSP")
    ("r c" sw-claude "Claude chat")
    ("r a" sw-claude-with-options "Claude with options")
    ("r v" sw-claude-worktree "Claude in a worktree")
    ("r C" sw-claude-continue "Claude continue")
    ("r R" sw-claude-resume "Claude resume")
    ("r n" sw-claude-new-instance "New instance")
    ("r d" sw-claude-in-directory "Start in directory")
    ("r s" sw-claude-select-session "Switch session")
    ("r t" sw-claude-toggle "Toggle Claude")
    ("r r" sw-claude-send-region "Send region")
    ("r p" sw-claude-send-command "Send command")
    ("r x" sw-claude-send-command-with-context
     "Send with context")
    ("r b" sw-claude-send-buffer-file
     "Send buffer file")
    ("r m" sw-claude-cycle-mode "Cycle mode")
    ("r k" sw-claude-kill "End session")
    ("r g" sw-claude-commit "Build commits")
    ("r G" sw-claude-commit-finish "Finish reviewed commits")
    ("r l" sw-claude-trace-menu "Trace sessions")
    ("r f" sw-claude-trace-follow "Follow sessions")
    ("r $" sw-claude-shell "Sandbox shell")
    ("r S" sw-claude-airlock-menu "Sandbox menu")
    ("r w" eglot-reconnect "Reconnect Eglot")

    ;; Insert
    ("i"   nil "Insert")
    ("i d" sw-insert-date "Date")
    ("i t" sw-insert-datetime "Datetime")
    ("i e" sw-insert-email "Email")
    ("i y" consult-yank-pop "From kill ring")
    ("i s" yas-insert-snippet "Snippet")

    ;; Notes
    ("n"   nil "Notes")
    ("n n" sw-notes-new "New note")
    ("n f" sw-notes-find "Find note")
    ("n s" sw-notes-search "Search notes")
    ("n j" org-journal-new-entry "Journal entry")))

;; SPC m dispatches to the mode-local keymap via menu-item filter.
;; which-key can't introspect :filter, so the label is set separately.
(define-key sw-leader-map "m"
  `(menu-item "Local mode" nil
    :filter ,(lambda (&optional _)
               (sw-local-leader-keymap))))
(which-key-add-key-based-replacements "SPC m" "Local mode")

;; Window navigation bindings (arrows, YNAE, splits).
;; "w" for window, "l" kept for muscle memory.
(sw-define-window-nav-keys "w" "Window")
(sw-define-window-nav-keys "l" "Window")

;;; Evil normal state bindings

(evil-define-key* 'normal 'global
  ;; Line operations
  (kbd "M-o") #'delete-blank-lines
  (kbd "C-k") #'join-line
  (kbd "C-a") #'join-line
  (kbd "B")   #'beginning-of-line-text
  (kbd "E")   #'end-of-line

  ;; Buffer navigation
  (kbd "]b") #'next-buffer
  (kbd "[b") #'previous-buffer

  ;; Git hunk navigation
  (kbd "]g") #'diff-hl-next-hunk
  (kbd "[g") #'diff-hl-previous-hunk

  ;; Commenting
  (kbd "gc") #'evilnc-comment-operator

  ;; Alignment
  (kbd "gl") #'evil-lion-left
  (kbd "gL") #'evil-lion-right

  ;; Quick commands with ;
  (kbd ";w") #'save-buffer
  (kbd ";q") #'evil-quit
  (kbd ";d") #'sw-kill-buffer

  ;; Symbol highlight (stay at point, use n/N to navigate)
  (kbd "*")  #'sw-highlight-symbol-at-point
  (kbd "n")  #'sw-search-next
  (kbd "N")  #'sw-search-previous
  [escape]   #'evil-ex-nohighlight)

;;; Evil visual state bindings

(evil-define-key* 'visual 'global
  (kbd "gc") #'evilnc-comment-operator
  (kbd "gl") #'evil-lion-left
  (kbd "gL") #'evil-lion-right
  (kbd ";f") #'sw-format-region)

;;; Emacs Lisp mode bindings

(defvar sw-elisp-local-map (make-sparse-keymap)
  "Local leader keymap for Emacs Lisp modes.")

(sw-define-keys sw-elisp-local-map
  '(("r"   sw-ielm-toggle "Toggle REPL")
    ("e"   nil "Eval")
    ("e b" eval-buffer "Eval buffer")
    ("e r" eval-region "Eval region")
    ("e e" eval-last-sexp "Eval last sexp")
    ("e d" eval-defun "Eval defun")))

(dolist (mode '(emacs-lisp-mode lisp-interaction-mode))
  (push (cons mode sw-elisp-local-map)
        sw-local-leader-alist))

;;; Python mode bindings

(with-eval-after-load 'python
  (defvar sw-python-local-map (make-sparse-keymap)
    "Local leader keymap for Python modes.")

  (sw-define-keys sw-python-local-map
    '(("f"   sw-python-toggle-fstring "Toggle f-string")
      ("r"   sw-python-repl-toggle "Toggle REPL")
      ("i"   nil "Import")
      ("i o" sw-python-sort-imports "Sort imports (ruff)")
      ("t"   nil "Test")
      ("t t" python-pytest-run-def-or-class-at-point
       "Test at point")
      ("t f" python-pytest-file-dwim "Test file")
      ("t a" python-pytest "Test all")
      ("t r" python-pytest-repeat "Repeat last")
      ("t p" python-pytest-dispatch
       "Pytest dispatch")))

  (dolist (mode '(python-mode python-ts-mode))
    (push (cons mode sw-python-local-map)
          sw-local-leader-alist)))

;;; SQL mode bindings

(with-eval-after-load 'sql
  (defvar sw-sql-local-map (make-sparse-keymap)
    "Local leader keymap for SQL modes.")

  (sw-define-keys sw-sql-local-map
    '(("r" sw-sql-repl-toggle "Toggle REPL")))

  (push (cons 'sql-mode sw-sql-local-map)
        sw-local-leader-alist))

;;; Go mode bindings

(with-eval-after-load 'go-ts-mode
  (defvar sw-go-local-map (make-sparse-keymap)
    "Local leader keymap for Go modes.")

  (sw-define-keys sw-go-local-map
    `(("t"   nil "Test")
      ("t t" go-test-current-test "Test at point")
      ("t f" go-test-current-file "Test file")
      ("t a" go-test-current-project "Test all")
      ("b"   nil "Build")
      ("b r" ,(lambda () (interactive)
                (compile "go run ."))
       "Run")
      ("b b" ,(lambda () (interactive)
                (compile "go build"))
       "Build")))

  (push (cons 'go-ts-mode sw-go-local-map)
        sw-local-leader-alist))

;;; Eat mode bindings

(with-eval-after-load 'eat
  (evil-define-key* 'normal eat-mode-map
    (kbd "B")   #'beginning-of-line
    (kbd "E")   #'end-of-line
    (kbd "0")   #'beginning-of-line
    (kbd "$")   #'end-of-line
    (kbd "G")   #'end-of-buffer
    (kbd "gg")  #'beginning-of-buffer
    (kbd "C-u") #'evil-scroll-up
    (kbd "C-d") #'evil-scroll-down
    (kbd "RET") #'evil-insert-state
    (kbd "dd")  #'sw-eat-interrupt
    (kbd "p")   #'sw-eat-yank)

  ;; Most terminals cannot send C-, but all can send M-,
  (evil-define-key* '(normal insert) eat-mode-map
    (kbd "C-,") #'sw-eat-zsh-history-pick
    (kbd "M-,") #'sw-eat-zsh-history-pick)

  ;; Semi-char mode bindings
  (define-key eat-semi-char-mode-map
    (kbd "<escape>") #'evil-normal-state)
  (define-key eat-semi-char-mode-map
    (kbd "C-<backspace>") #'sw-eat-backward-kill-word)
  (define-key eat-semi-char-mode-map
    (kbd "C-y") #'sw-eat-yank)
  (dolist (key '("C-," "M-,"))
    (define-key eat-semi-char-mode-map (kbd key) #'sw-eat-zsh-history-pick))

  ;; Full key passthrough for SSH, screen and remote vim.
  ;; eat binds C-M-m (M-RET) to plain eat-semi-char-mode in char mode,
  ;; rebind it so the toggle also restores the evil state.
  (define-key eat-semi-char-mode-map (kbd "M-RET") #'sw-eat-passthrough-toggle)
  (define-key eat-char-mode-map (kbd "C-M-m") #'sw-eat-passthrough-toggle)

  ;; Keys forwarded straight to the terminal (C-u for shell kill-line)
  (dolist (key '("M-<backspace>" "M-d" "M-f" "M-b"
                 "C-<left>" "C-<right>" "C-k" "C-j" "C-u"))
    (define-key eat-semi-char-mode-map (kbd key) #'eat-self-input))

  ;; Text scaling (override eat-self-input)
  (dolist (key '("C-=" "C-+" "C--" "C-0"))
    (define-key eat-semi-char-mode-map
                (kbd key) #'global-text-scale-adjust)))

;;; Evil-snipe bindings

(with-eval-after-load 'evil-snipe
  ;; RET/S-RET act as aliases for n/N during active snipe
  (define-key evil-snipe-parent-transient-map
              (kbd "RET") #'sw-search-next)
  (define-key evil-snipe-parent-transient-map
              (kbd "S-<return>") #'sw-search-previous))

;;; Wgrep mode bindings

(with-eval-after-load 'wgrep
  (evil-define-key* 'normal grep-mode-map
    "i"  #'wgrep-change-to-wgrep-mode)
  (evil-define-key* 'normal wgrep-mode-map
    ";w" #'wgrep-finish-edit
    ";q" #'wgrep-abort-changes))

;;; Dired mode bindings

(with-eval-after-load 'dired
  (evil-define-key* 'normal dired-mode-map
    (kbd "TAB")       #'dired-subtree-toggle
    (kbd "<backtab>") #'dired-subtree-remove
    (kbd "/")         #'dired-narrow-fuzzy))

;;; Magit bindings

(with-eval-after-load 'transient
  (keymap-set transient-map "<escape>" #'transient-quit-all))

(with-eval-after-load 'magit
  ;; Unbind h/l keys for Evil compatibility (allow cursor movement)
  (define-key magit-mode-map (kbd "l") nil)
  (define-key magit-mode-map (kbd "h") nil))

;;; Git rebase bindings
;; n, a bindings match custom keyboard layout (up/down)

(with-eval-after-load 'git-rebase
  (define-key git-rebase-mode-map
    (kbd "K") #'git-rebase-move-line-up)
  (define-key git-rebase-mode-map
    (kbd "J") #'git-rebase-move-line-down)
  (define-key git-rebase-mode-map
    (kbd "N") #'git-rebase-move-line-up)
  (define-key git-rebase-mode-map
    (kbd "A") #'git-rebase-move-line-down))

;;; Git timemachine bindings

(with-eval-after-load 'git-timemachine
  (evil-define-key* 'normal git-timemachine-mode-map
    (kbd "C-n") #'git-timemachine-show-previous-revision
    (kbd "C-a") #'git-timemachine-show-next-revision))

(provide 'sw-keybindings)
;;; sw-keybindings.el ends here
