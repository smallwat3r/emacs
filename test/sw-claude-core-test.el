;;; sw-claude-core-test.el --- Tests of sw-claude-core -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-test-helpers)
(require 'sw-claude-core)

;;; Session buffers

(ert-deftest sw-claude-core-test-buffer-name-round-trip ()
  (sw-test-with-temp-dir
    (let* ((name (sw-claude--buffer-name default-directory "review"))
           (buffer (get-buffer-create name)))
      (unwind-protect
          (progn
            (should (sw-claude--buffer-p name))
            (should (sw-claude--buffer-p buffer))
            (should (equal (sw-claude--instance-of name) "review"))
            (should (equal (sw-claude--instance-name buffer) "review"))
            (should (file-equal-p (sw-claude--buffer-dir buffer)
                                  default-directory)))
        (kill-buffer buffer)))))

(ert-deftest sw-claude-core-test-buffer-names ()
  (should (equal (sw-claude--instance-of "*claude:~/code/x/*") nil))
  (with-temp-buffer
    (rename-buffer "*claude:~/code/x/*" t)
    (should (equal (sw-claude--instance-name (current-buffer)) "default")))
  ;; The buffers of the launcher's output and of the sandbox shell
  (dolist (name '("*claude-commit:~/code/x/*" "*claude-trace*"
                  "*claude-airlock*" "*claude-shell:~/code/x*"))
    (should-not (sw-claude--buffer-p name))))

;;; The project directory

(ert-deftest sw-claude-core-test-project-dir-is-the-project-root ()
  (sw-test-with-git-repo
    (make-directory "sub")
    (let ((root default-directory)
          (default-directory (expand-file-name "sub/")))
      (with-temp-buffer
        (let ((dir (sw-claude--project-dir)))
          (should (directory-name-p dir))
          (should (file-equal-p dir root)))))))

(ert-deftest sw-claude-core-test-project-dir-outside-a-project ()
  (sw-test-with-temp-dir
    (with-temp-buffer
      (should (equal (sw-claude--project-dir) default-directory)))))

;;; What the launcher says as a session ends

(ert-deftest sw-claude-core-test-launcher-report ()
  (with-temp-buffer
    (insert "  the TUI\nclaude-airlock: 2 files left behind\r\n"
            "  a.txt\r\n\nProcess claude finished\n")
    (should (equal (sw-claude--launcher-report)
                   "claude-airlock: 2 files left behind\n  a.txt")))
  ;; The TUI indents what it shows, a line of it is not the launcher's
  (with-temp-buffer
    (insert "  claude-airlock: quoted in a reply\n")
    (should-not (sw-claude--launcher-report))))

(provide 'sw-claude-core-test)
;;; sw-claude-core-test.el ends here
