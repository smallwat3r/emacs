;;; sw-tools.el --- Miscellaneous tools -*- lexical-binding: t -*-

;;; Commentary:
;; Various utilities and tools.

;;; Code:

;;; Browser configuration

(when sw-is-linux
  (setq browse-url-browser-function
        (if (executable-find "firefox")
            'browse-url-firefox
          'browse-url-xdg-open)))

;;; Goto address - highlight URLs and email addresses

(use-package goto-addr
  :ensure nil
  :hook ((prog-mode . goto-address-prog-mode)
         (text-mode . goto-address-mode))
  :custom
  (goto-address-url-face 'link)
  (goto-address-mail-face 'link))

;;; PDF viewing

(use-package pdf-tools
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :custom
  (pdf-view-display-size 'fit-page)
  :config
  (pdf-tools-install :no-query))

;;; Password management

(use-package pass
  :commands pass)

(use-package password-store
  :commands (password-store-copy
             password-store-get))

;; Auth source for pass
(use-package auth-source-pass
  :ensure nil
  :hook (sw-first-input . auth-source-pass-enable))

;;; Rest client

(use-package restclient
  :mode ("\\.http\\'" . restclient-mode))

;;; Pinentry for GPG

(defvar pinentry--connection-process-list)
(declare-function pinentry-start "pinentry" (&optional quiet))
(declare-function pinentry-stop "pinentry" ())

(use-package pinentry
  :hook (sw-first-input . pinentry-start))

(defun sw-pinentry-claim ()
  "Make this Emacs the one that answers the gpg prompts.
Every Emacs listens on the same socket path and the last one to start
gets the prompts, so the daemon can take them from the Emacs in use.
It may have no frame to prompt in, and gpg then reports the signature
as cancelled.  `pinentry-start' does nothing when this Emacs already
listens, even on a socket that was replaced, hence the stop.

Does nothing while a prompt is open here, stopping would cancel it.
Errors are only reported, they must not prevent git from running."
  (with-demoted-errors "Pinentry claim failed: %S"
    (require 'pinentry)
    (unless pinentry--connection-process-list
      (pinentry-stop)
      (pinentry-start 'quiet))))

;; Added once Magit is loaded, an earlier `add-hook' would replace the
;; default value of the hook, which saves the repository buffers
(with-eval-after-load 'magit-process
  (add-hook 'magit-pre-start-git-hook #'sw-pinentry-claim))

;;; Helpful - better help buffers

(use-package helpful
  :commands (helpful-callable
             helpful-variable
             helpful-key
             helpful-at-point))

;;; Whitespace cleanup (only on edited lines)

(use-package ws-butler
  :hook ((prog-mode text-mode) . ws-butler-mode))

(provide 'sw-tools)
;;; sw-tools.el ends here
