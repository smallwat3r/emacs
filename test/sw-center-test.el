;;; sw-center-test.el --- Tests of sw-center -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-center)

(ert-deftest sw-center-test-keeps-the-margins-of-the-buffer ()
  (save-window-excursion
    (with-temp-buffer
      ;; As diff-hl does for its markers
      (setq left-margin-width 1)
      (set-window-buffer nil (current-buffer))
      (let* ((sw-center-width (- (window-body-width) 6))
             (squashed (1+ (window-body-width))))
        (unwind-protect
            (progn
              (sw-center-mode 1)
              (should (equal (window-margins) '(3 . 3)))
              ;; No room to centre the text
              (setq sw-center-width squashed)
              (sw-center--update)
              (should (equal (window-margins) '(1))))
          (sw-center-mode -1))
        (should (equal (window-margins) '(1)))))))

(ert-deftest sw-center-test-splits-a-centred-window ()
  (let ((width (frame-width))
        (height (frame-height))
        (sw-center-width 100))
    (unwind-protect
        (save-window-excursion
          (set-frame-size nil 200 50)
          (delete-other-windows)
          (sw-center-mode 1)
          (should (equal (window-margins) '(50 . 50)))
          (let ((new (split-window-right)))
            ;; Not run by batch, which has no redisplay
            (run-hooks 'window-configuration-change-hook)
            (dolist (window (list (selected-window) new))
              (should-not (car (window-margins window))))
            (delete-window new))
          (run-hooks 'window-configuration-change-hook)
          (should (equal (window-margins) '(50 . 50)))
          (sw-center-mode -1)
          (should-not (window-parameter nil 'min-margins)))
      (sw-center-mode -1)
      (set-frame-size nil width height))))

(provide 'sw-center-test)
;;; sw-center-test.el ends here
