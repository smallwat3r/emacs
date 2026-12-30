;;; sw-dired.el --- Dired configuration -*- lexical-binding: t -*-

;;; Commentary:
;; Dired file manager enhancements.

;;; Code:

(use-package dired
  :ensure nil
  :custom
  (dired-listing-switches (if sw-is-mac "-alh"
                           "-alh --group-directories-first"))
  (dired-dwim-target t)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'top)
  (dired-kill-when-opening-new-dired-buffer t)
  (dired-auto-revert-buffer t)
  :config
  (put 'dired-find-alternate-file 'disabled nil))

(use-package dired-x
  :ensure nil
  :after dired
  :hook (dired-mode . dired-omit-mode)
  :config
  (setq dired-omit-files
        (concat dired-omit-files "\\|^\\..+$")))

;; Icons in dired
(use-package nerd-icons-dired
  :hook (dired-mode . nerd-icons-dired-mode))

;; Colorful file names by type
(use-package diredfl
  :hook (dired-mode . diredfl-mode))

;; The two packages below depend on it and come from the same repository.
;; Elpaca only shares a clone with packages queued earlier: left to be queued
;; as a dependency, it checks out the repository at the same time as
;; dired-subtree, and either can fail on the lock of git.
(use-package dired-hacks-utils)

;; Subtree expansion
(use-package dired-subtree
  :after dired
  :custom
  (dired-subtree-use-backgrounds nil))

;; Narrow dired buffer
(use-package dired-narrow
  :after dired)

(provide 'sw-dired)
;;; sw-dired.el ends here
