;;; sw-elpaca.el --- Elpaca package manager bootstrap -*- lexical-binding: t -*-

;;; Commentary:
;; Bootstrap elpaca and integrate with use-package.

;;; Code:

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-lock-file (expand-file-name "elpaca-lock.el" sw-config-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
;; The installer below is that of elpaca, but for the commit it checks out
(defun sw-elpaca--locked-ref ()
  "Return the commit of elpaca in `elpaca-lock-file', or nil if it has none.
The installer runs what it clones before elpaca reads the lock file, it
would be the latest commit, whatever it is."
  (when (file-readable-p elpaca-lock-file)
    (with-temp-buffer
      (insert-file-contents elpaca-lock-file)
      (let ((entry (alist-get 'elpaca (read (current-buffer)))))
        (plist-get (plist-get entry :recipe) :ref)))))

;; Full clone (no :depth): elpaca-use-package lives in this same checkout
;; and the lock file pins it to an older commit, which a shallow clone of
;; elpaca's current HEAD does not contain, so its install fails and every
;; `:ensure (:wait t)' after it errors out.
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth nil :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref)
                                            (sw-elpaca--locked-ref)
                                            "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Use lock file for reproducible installs
(add-to-list 'elpaca-menu-functions #'elpaca-menu-lock-file)

;; Integrate elpaca with use-package
(elpaca elpaca-use-package
  (elpaca-use-package-mode))
(elpaca-wait)
(setq use-package-always-defer t
      use-package-always-ensure t
      use-package-expand-minimally t
      use-package-compute-statistics nil)

(provide 'sw-elpaca)
;;; sw-elpaca.el ends here
