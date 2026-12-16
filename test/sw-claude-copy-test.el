;;; sw-claude-copy-test.el --- Tests of sw-claude-copy -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'ert)
(require 'sw-claude-copy)

(defun sw-claude-copy-test--words (count)
  "Return COUNT words of prose, one line of them."
  (mapconcat #'identity (make-list count "lorem") " "))

;;; Line mode's gutter

(ert-deftest sw-claude-copy-test-gutter-left ()
  (with-temp-buffer
    (insert "| reply\nno gutter")
    (should (= (sw-claude--gutter-left 1) 2))
    (should (= (sw-claude--gutter-left 2) 1))
    (should (= (sw-claude--gutter-left 5) 0))
    (should-not (sw-claude--gutter-left (- (point-max) 2)))))

(ert-deftest sw-claude-copy-test-strip-gutter ()
  ;; From the start of a row, from inside its gutter, and past it
  (should (equal (sw-claude--strip-gutter "| one\n| two\n|\n| three" 2)
                 "one\ntwo\n\nthree"))
  (should (equal (sw-claude--strip-gutter " one\n| two" 1) "one\ntwo"))
  (should (equal (sw-claude--strip-gutter "ne\n| two" 0) "ne\ntwo"))
  ;; A first line with no gutter is kept whole
  (should (equal (sw-claude--strip-gutter "plain\n| two" nil) "plain\ntwo")))

(ert-deftest sw-claude-copy-test-strip-gutter-keeps-other-lines ()
  ;; The launcher's own lines have no gutter, nor does a | that starts
  ;; text of its own
  (should (equal (sw-claude--strip-gutter
                  "| a\nclaude-airlock: done\n| b\n|x" 2)
                 "a\nclaude-airlock: done\nb\n|x")))

;;; Reflowing prose

(ert-deftest sw-claude-copy-test-prose-line-p ()
  (should (sw-claude--prose-line-p "Plain words"))
  (should-not (sw-claude--prose-line-p "  indented code"))
  (should-not (sw-claude--prose-line-p "- a list item"))
  (should-not (sw-claude--prose-line-p "+ an added line"))
  (should-not (sw-claude--prose-line-p "● a tool call"))
  (should-not (sw-claude--prose-line-p "⎿ its output"))
  (should-not (sw-claude--prose-line-p "| a gutter")))

(ert-deftest sw-claude-copy-test-reflow-joins-wrapped-prose ()
  (let ((long (sw-claude-copy-test--words 14)))
    (should (equal (sw-claude--reflow (concat long "\nipsum dolor"))
                   (concat long " ipsum dolor")))))

(ert-deftest sw-claude-copy-test-reflow-leaves-short-copies ()
  (should (equal (sw-claude--reflow "short\nlines") "short\nlines")))

(ert-deftest sw-claude-copy-test-reflow-keeps-breaks ()
  (let ((long (sw-claude-copy-test--words 14)))
    ;; Before code, after a list item, and at the end of a paragraph
    (dolist (text (list (concat long "\n  (code)")
                        (concat "- " long "\nnext")
                        (concat long "\n\nnext")))
      (should (equal (sw-claude--reflow text) text)))))

;;; Cleaning a copy

(ert-deftest sw-claude-copy-test-clean-copy-of-the-native-ui ()
  ;; Its padding and its two-space margin go
  (should (equal (sw-claude--clean-copy "  Hello there   \n  second line  " nil)
                 "Hello there\nsecond line")))

(ert-deftest sw-claude-copy-test-clean-copy-of-line-mode ()
  (should (equal (sw-claude--clean-copy "| Hello  \n| World" 2)
                 "Hello\nWorld"))
  ;; A copy that starts past the gutter, the rows after it have theirs
  (should (equal (sw-claude--clean-copy "llo\n| World" 0) "llo\nWorld")))

(ert-deftest sw-claude-copy-test-filter-session-copy ()
  (with-temp-buffer
    (insert "| first   \n| second")
    (add-function :around (local 'filter-buffer-substring-function)
                  #'sw-claude--filter-session-copy)
    (should (equal (filter-buffer-substring 3 (point-max)) "first\nsecond"))
    ;; The gutter is measured before the text is deleted
    (should (equal (filter-buffer-substring (point-min) (point-max) t)
                   "first\nsecond"))
    (should (= (buffer-size) 0))))

(ert-deftest sw-claude-copy-test-filter-output-copy ()
  ;; The launcher's output loses the gutter alone, no line is wrapped
  (with-temp-buffer
    (insert "| keep  \n| this")
    (add-function :around (local 'filter-buffer-substring-function)
                  #'sw-claude--filter-output-copy)
    (should (equal (filter-buffer-substring (point-min) (point-max))
                   "keep  \nthis"))))

(provide 'sw-claude-copy-test)
;;; sw-claude-copy-test.el ends here
