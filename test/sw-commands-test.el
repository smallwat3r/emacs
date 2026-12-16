;;; sw-commands-test.el --- Tests of sw-commands -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-commands)

(defun sw-commands-test--killed (text)
  "Return what `sw-backward-kill-word' would kill at the end of TEXT."
  (with-temp-buffer
    (insert text)
    (buffer-substring (sw--backward-kill-word-boundary (point)) (point))))

(ert-deftest sw-commands-test-backward-kill-word-boundary ()
  (should (equal (sw-commands-test--killed "foo bar") "bar"))
  ;; Stops at underscores and hyphens, and takes them with the word
  ;; before them when they end the text
  (should (equal (sw-commands-test--killed "foo_bar") "bar"))
  (should (equal (sw-commands-test--killed "foo-bar") "bar"))
  (should (equal (sw-commands-test--killed "foo_") "foo_"))
  (should (equal (sw-commands-test--killed "x foo--") "foo--"))
  ;; One space goes with the word before it, more go on their own
  (should (equal (sw-commands-test--killed "foo bar ") "bar "))
  (should (equal (sw-commands-test--killed "foo bar   ") "   "))
  ;; Punctuation goes with the word before it
  (should (equal (sw-commands-test--killed "x = foo.bar()") "bar()"))
  (should (equal (sw-commands-test--killed "") "")))

(ert-deftest sw-commands-test-notes-slug ()
  (should (equal (sw-notes--slug "Hello, World!") "hello-world"))
  (should (equal (sw-notes--slug "  --Meeting  2026/12/16--  ")
                 "meeting-2026-12-16"))
  (should (equal (sw-notes--slug "already-a-slug") "already-a-slug"))
  ;; Letters outside ASCII are dropped
  (should (equal (sw-notes--slug "Café") "caf"))
  (should (equal (sw-notes--slug "!!!") "")))

(provide 'sw-commands-test)
;;; sw-commands-test.el ends here
