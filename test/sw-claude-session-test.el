;;; sw-claude-session-test.el --- Tests of the sessions of sw-claude -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  Apart from sw-claude-test.el, which a fresh
;; Emacs loads with no module of the config.  No launcher, terminal or
;; tmux is started: processes and programs of the tests stand in for
;; them.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'sw-test-helpers)
(require 'sw-claude)

;;; Sending to a session

(defmacro sw-claude-session-test--sent (&rest body)
  "Run BODY, return what it sends to a session, (TEXT SWITCH)."
  (declare (indent 0) (debug t))
  (let ((sent (make-symbol "sent")))
    `(let (,sent)
       (cl-letf (((symbol-function 'sw-claude--send)
                  (lambda (text &optional switch)
                    (setq ,sent (list text switch)))))
         ,@body)
       ,sent)))

(defun sw-claude-session-test--reference (text)
  "Return what is sent with a command from a file of TEXT, after its name.
Point is at the first | of TEXT, with the region up to the second one
when there are two."
  (sw-test-with-temp-dir
    (with-temp-file "file.txt")
    (let ((file (expand-file-name "file.txt")))
      (with-temp-buffer
        (insert text)
        (setq buffer-file-name file)
        (goto-char (point-min))
        (search-forward "|")
        (delete-char -1)
        (let ((start (point))
              (transient-mark-mode t))
          (when (search-forward "|" nil t)
            (delete-char -1)
            (push-mark start t t))
          (unwind-protect
              (let ((sent (car (sw-claude-session-test--sent
                                 (sw-claude-send-command-with-context "why?")))))
                (string-remove-prefix
                 (format "why?\n@%s:" (file-truename file)) sent))
            (set-buffer-modified-p nil)
            (setq buffer-file-name nil)))))))

(ert-deftest sw-claude-session-test-command-with-context ()
  (dolist (case '(("1\n2|\n3\n" . "2")
                  ("1\n|2\n3|\n4\n" . "2-3")
                  ;; Whole lines, the region ends at the start of the next
                  ("1\n|2\n3\n|4\n" . "2-3")
                  ("1\n|2\n|3\n" . "2-2")
                  ("1\n|2|\n3\n" . "2-2")
                  ("1\n|\n|3\n" . "2-2")))
    (ert-info ((format "%S" (car case)))
      (should (equal (sw-claude-session-test--reference (car case))
                     (cdr case)))))
  ;; A buffer with no file has nothing to refer to
  (with-temp-buffer
    (should (equal (sw-claude-session-test--sent
                     (sw-claude-send-command-with-context "why?" t))
                   '("why?" t)))))

(provide 'sw-claude-session-test)
;;; sw-claude-session-test.el ends here
