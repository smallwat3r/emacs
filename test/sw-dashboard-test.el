;;; sw-dashboard-test.el --- Tests of sw-dashboard -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'dired)
(require 'sw-dashboard)
(require 'sw-test-helpers)

(defun sw-dashboard-test--shown-over (buffer)
  "Return non-nil if the dashboard takes the place of BUFFER at startup."
  (switch-to-buffer buffer)
  (unwind-protect
      (progn
        (sw-dashboard--startup-display)
        (equal (buffer-name (window-buffer)) sw-dashboard-buffer-name))
    (when (get-buffer sw-dashboard-buffer-name)
      (kill-buffer sw-dashboard-buffer-name))))

(ert-deftest sw-dashboard-test-leaves-what-was-opened ()
  (should (sw-dashboard-test--shown-over (get-scratch-buffer-create)))
  (sw-test-with-temp-dir
    (dolist (buffer (list (find-file-noselect "file.txt")
                          (dired-noselect default-directory)))
      (should-not (sw-dashboard-test--shown-over buffer))
      (kill-buffer buffer))))

(provide 'sw-dashboard-test)
;;; sw-dashboard-test.el ends here
