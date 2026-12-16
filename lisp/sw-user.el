;;; sw-user.el --- Personal details -*- lexical-binding: t -*-

;;; Commentary:
;; Who uses this configuration, and where their files are.  Kept in a
;; module of its own, so that those that need them require it.

;;; Code:

(defconst sw-full-name "Matt Petiteau"
  "The full name of the user.")

(defconst sw-email-addresses '("mpetiteau.pro@gmail.com" "matt@smallwat3r.com")
  "The email addresses of the user, the main one first.")

(defconst sw-email (car sw-email-addresses)
  "The main email address of the user.")

(defconst sw-dotfiles-directory "~/dotfiles/"
  "The directory of the user's dotfiles.")

(provide 'sw-user)
;;; sw-user.el ends here
