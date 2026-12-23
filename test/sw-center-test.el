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

(provide 'sw-center-test)
;;; sw-center-test.el ends here
