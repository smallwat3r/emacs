;;; sw-eglot.el --- Eglot configuration -*- lexical-binding: t -*-

;;; Commentary:
;; Eglot LSP client configuration

;;; Code:

(declare-function pet-executable-find "pet" (executable &optional search-globally))

(use-package eglot
  :ensure nil
  :commands (eglot-code-actions eglot-rename
             eglot-find-implementation)
  :hook ((python-ts-mode
          go-ts-mode
          rust-ts-mode
          typescript-ts-mode
          tsx-ts-mode
          js-ts-mode
          bash-ts-mode
          terraform-mode)
         . eglot-ensure)
  :init
  ;; Disable inline diagnostics to keep the UI minimal
  (setq eglot-stay-out-of '(flymake))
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
  ;; Server configurations
  (dolist (server '(((python-mode python-ts-mode)
                     "basedpyright-langserver" "--stdio")
                    ((rust-mode rust-ts-mode)
                     "rust-analyzer")
                    ((go-mode go-ts-mode)
                     "gopls")
                    ((typescript-ts-mode js-ts-mode tsx-ts-mode)
                     "typescript-language-server" "--stdio")
                    (terraform-mode
                     "terraform-ls" "serve")))
    (add-to-list 'eglot-server-programs
                 (cons (car server) (cdr server))))

  ;; Never start an LSP server over Tramp. Treat remote boxes as if no
  ;; servers are installed, avoiding slow connections and "Server died"
  ;; errors when the binary is missing on the remote PATH.
  (advice-add 'eglot-ensure :before-while
              (lambda (&rest _)
                (not (file-remote-p default-directory)))))

;;; Missing servers

(defvar sw-eglot-servers
  '((python-ts-mode . "basedpyright-langserver")
    (rust-ts-mode . "rust-analyzer")
    (go-ts-mode . "gopls")
    (typescript-ts-mode . "typescript-language-server")
    (tsx-ts-mode . "typescript-language-server")
    (js-ts-mode . "typescript-language-server")
    (bash-ts-mode . "bash-language-server")
    (terraform-mode . "terraform-ls"))
  "The LSP server of each mode that starts eglot.")

(defvar sw-eglot--servers-warned nil
  "The servers a warning has already said are missing.")

(defun sw-eglot-warn-missing-server ()
  "Warn that the LSP server of the current mode is missing, once for each.
For the hook of the mode.  Its library says less, as Org loads those of
its Babel languages with the first org file."
  (when-let* ((server (alist-get major-mode sw-eglot-servers))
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

(dolist (entry sw-eglot-servers)
  (add-hook (intern (format "%s-hook" (car entry)))
            #'sw-eglot-warn-missing-server))

;; Consult integration for eglot
(use-package consult-eglot
  :after (consult eglot)
  :commands consult-eglot-symbols)

;; Eglot booster - IO buffering for better performance
(use-package eglot-booster
  :ensure (:host github :repo "jdtsmith/eglot-booster")
  ;; :demand is required: with `use-package-always-defer', :after alone
  ;; never loads the package and the mode would never be enabled
  :after eglot
  :demand t
  :when (executable-find "emacs-lsp-booster")
  :init
  ;; Only use IO buffering, native JSON on Emacs 30+ is faster
  (setq eglot-booster-io-only t)
  :config
  (eglot-booster-mode 1))

(provide 'sw-eglot)
;;; sw-eglot.el ends here
