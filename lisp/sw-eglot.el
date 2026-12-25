;;; sw-eglot.el --- Eglot configuration -*- lexical-binding: t -*-

;;; Commentary:
;; Eglot LSP client configuration

;;; Code:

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
MODE, and says when PROGRAM is missing.")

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
  (add-hook 'eglot-managed-mode-hook #'sw-eglot--no-diagnostics-in-echo-area)

  ;; Never start an LSP server over Tramp. Treat remote boxes as if no
  ;; servers are installed, avoiding slow connections and "Server died"
  ;; errors when the binary is missing on the remote PATH.
  (advice-add 'eglot-ensure :before-while
              (lambda (&rest _)
                (not (file-remote-p default-directory)))))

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
    ;; Not `warn', init.el hides its type
    (display-warning 'sw-eglot
                     (format "LSP server %s not found in PATH" server))))

(dolist (mode (mapcan (lambda (server) (copy-sequence (car server)))
                      sw-eglot-servers))
  (let ((hook (intern (format "%s-hook" mode))))
    (add-hook hook #'eglot-ensure)
    (add-hook hook #'sw-eglot-warn-missing-server)))

;; Consult integration for eglot
(use-package consult-eglot
  :after (consult eglot)
  :commands consult-eglot-symbols)

(provide 'sw-eglot)
;;; sw-eglot.el ends here
