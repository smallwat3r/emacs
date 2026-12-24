;;; sw-modeline-test.el --- Tests of sw-modeline -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-modeline)

(ert-deftest sw-modeline-test-info-is-at-the-right ()
  (should (equal (sw--echo-area-line "Saved" "a.txt" 20) "Saved         a.txt"))
  (should (equal (sw--echo-area-line "" "a.txt" 10) "    a.txt"))
  ;; Wide characters take two columns each
  (dolist (texts '(("Saved" "日本語.txt") ("日本語" "a.txt")))
    (should (= (string-width (sw--echo-area-line (car texts) (cadr texts) 40))
               39)))
  ;; One space at least when there is no room
  (should (equal (sw--echo-area-line "Saved" "a.txt" 5) "Saved a.txt")))

(provide 'sw-modeline-test)
;;; sw-modeline-test.el ends here
