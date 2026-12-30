;;; sw-eglot.el --- Eglot configuration -*- lexical-binding: t -*-

;;; Commentary:
;; Eglot LSP client configuration

;;; Code:

(require 'project)
(require 'seq)

(declare-function pet-executable-find "pet" (executable &optional search-globally))

(defvar sw-eglot-servers
  '(((python-ts-mode python-mode) "basedpyright-langserver" "--stdio")
    ((rust-ts-mode) "rust-analyzer")
    ((go-ts-mode) "gopls")
    ((typescript-ts-mode tsx-ts-mode js-ts-mode js-mode)
     "typescript-language-server" "--stdio")
    ((bash-ts-mode sh-mode) "bash-language-server" "start")
    ((terraform-mode) "terraform-ls" "serve"))
  "The LSP servers, each as ((MODE...) PROGRAM ARGUMENT...).
As in `eglot-server-programs', which they go to.  Eglot starts in every
MODE of a trusted project, see `sw-eglot-ensure', and says when PROGRAM
is missing.")

;;; Diagnostics

;; Eglot takes from Flymake the diagnostics it sends along when it asks for
;; code actions, and servers have no quick fix to offer without them.  So
;; Flymake runs, but shows nothing unasked, to keep the UI minimal:
;; `consult-flymake' lists what it found.

;; Flymake with the fix of CVE-2024-53920 runs no backend in a file that is
;; not trusted, unless it is known to be safe.  That of Eglot only shows what
;; the server said, newer versions of Eglot say so themselves
(put 'eglot-flymake-backend 'flymake-always-safe t)

(use-package flymake
  :ensure nil
  :custom
  ;; Without fringes it would widen the margin, to draw there
  (flymake-indicator-type nil))

(defun sw-eglot--hide-diagnostics ()
  "Have the diagnostics of Eglot leave the text they are about as it looks.
Without a face, and without the marker that goes before it."
  (dolist (type '(eglot-note eglot-warning eglot-error))
    (put type 'flymake-overlay-control
         (append '((face . nil) (before-string . nil))
                 (get type 'flymake-overlay-control)))))

(defun sw-eglot--no-diagnostics-in-echo-area ()
  "Keep the diagnostic at point out of the echo area.
For `eglot-managed-mode-hook'.  It would take the place of what the
server says of the symbol at point."
  (remove-hook 'eldoc-documentation-functions #'flymake-eldoc-function t))

(use-package eglot
  :ensure nil
  :commands (eglot-code-actions eglot-rename
             eglot-find-implementation)
  :custom
  ;; Performance
  (eglot-autoshutdown t)
  (eglot-events-buffer-config '(:size 0 :format lisp))
  (eglot-sync-connect nil)
  (eglot-connect-timeout 10)

  ;; Features
  (eglot-extend-to-xref t)
  (eglot-ignored-server-capabilities '(:inlayHintProvider))

  :config
  (dolist (server sw-eglot-servers)
    (add-to-list 'eglot-server-programs server))

  (sw-eglot--hide-diagnostics)
  (add-hook 'eglot-managed-mode-hook #'sw-eglot--no-diagnostics-in-echo-area))

;;; Trusted projects

;; A server runs code of the project it is started in: pet takes the server
;; itself from the virtualenv there, and rust-analyzer runs build scripts.  To
;; open a file of a project just cloned should not be enough for that.

(defcustom sw-eglot-trusted-directories nil
  "The directories Eglot starts in by itself, with those below them.
`sw-eglot-trust' adds to them."
  :type '(repeat directory)
  :risky t
  :group 'tools)

(defvar sw-eglot--refused nil
  "The projects that were not trusted when asked, not asked about again.")

(defun sw-eglot--root ()
  "Return the root of the project of this buffer, or its directory."
  (file-name-as-directory
   (file-truename (if-let* ((project (project-current)))
                      (project-root project)
                    default-directory))))

(defun sw-eglot--trusted-p (root)
  "Non-nil if ROOT is one of `sw-eglot-trusted-directories' or below one."
  (seq-some (lambda (directory) (file-in-directory-p root directory))
            sw-eglot-trusted-directories))

(defun sw-eglot-trust ()
  "Trust the project of this buffer, now and later, and start Eglot in it."
  (interactive)
  (let ((root (sw-eglot--root)))
    (setq sw-eglot--refused (delete root sw-eglot--refused))
    (unless (sw-eglot--trusted-p root)
      (customize-save-variable 'sw-eglot-trusted-directories
                               (cons (abbreviate-file-name root)
                                     sw-eglot-trusted-directories))))
  (eglot-ensure))

(defun sw-eglot--ask ()
  "Ask whether to trust the project of this buffer, once for each project.
For `post-command-hook', so that only a file the user looks at asks."
  (remove-hook 'post-command-hook #'sw-eglot--ask t)
  (let ((root (sw-eglot--root)))
    (cond ((sw-eglot--trusted-p root) (eglot-ensure))
          ((member root sw-eglot--refused))
          ((yes-or-no-p (format "Trust %s, its LSP server can run its code? "
                                (abbreviate-file-name root)))
           (sw-eglot-trust))
          (t
           (push root sw-eglot--refused)
           (message "%s" (substitute-command-keys
                          "Eglot is off here, \\[sw-eglot-trust] starts it"))))))

(defun sw-eglot-ensure ()
  "Start Eglot in this buffer if its project is trusted, else ask about it.
For the hooks of the modes.  Never over Tramp: remote boxes are treated
as if they had no servers, which avoids slow connections, and \"Server
died\" errors when the program is missing on the remote PATH."
  (when (and buffer-file-name
             (not (file-remote-p default-directory)))
    (let ((root (sw-eglot--root)))
      (cond ((sw-eglot--trusted-p root) (eglot-ensure))
            ((not (member root sw-eglot--refused))
             (add-hook 'post-command-hook #'sw-eglot--ask nil t))))))

;;; Missing servers

(defvar sw-eglot--servers-warned nil
  "The servers a warning has already said are missing.")

(defun sw-eglot--server (mode)
  "Return the program of the LSP server of MODE, nil if it has none."
  (cadr (seq-find (lambda (server) (memq mode (car server)))
                  sw-eglot-servers)))

(defun sw-eglot-warn-missing-server ()
  "Warn that the LSP server of the current mode is missing, once for each.
For the hook of the mode.  Its library says less, as Org loads those of
its Babel languages with the first org file."
  (when-let* ((server (sw-eglot--server major-mode))
              ((not (member server sw-eglot--servers-warned)))
              ;; No server is started there
              ((not (file-remote-p default-directory)))
              ;; pet also finds the one of a virtualenv
              ((not (if (bound-and-true-p pet-mode)
                        (pet-executable-find server)
                      (executable-find server)))))
    (push server sw-eglot--servers-warned)
    (display-warning 'sw-eglot
                     (format "LSP server %s not found in PATH" server))))

(dolist (mode (mapcan (lambda (server) (copy-sequence (car server)))
                      sw-eglot-servers))
  (let ((hook (intern (format "%s-hook" mode))))
    (add-hook hook #'sw-eglot-ensure)
    (add-hook hook #'sw-eglot-warn-missing-server)))

;; Consult integration for eglot
(use-package consult-eglot
  :after (consult eglot)
  :commands consult-eglot-symbols)

(provide 'sw-eglot)
;;; sw-eglot.el ends here
