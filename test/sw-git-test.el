;;; sw-git-test.el --- Tests of sw-git -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  Magit is not on the load path of the tests, a
;; class with the slots of its hunk sections stands in for them.

;;; Code:

(require 'eieio)
(require 'ert)
(require 'seq)
(require 'sw-test-helpers)

(declare-function sw-magit-diff--annotate-hunk "sw-git"
                  (section fmt blank old-face new-face))
(declare-function sw-magit-diff--hunk-max-line "sw-git" (section))

(defvar sw-magit-ssh-command)

(sw-test-require 'sw-git)

(defclass sw-git-test-hunk ()
  ((combined :initarg :combined :initform nil)
   (from-range :initarg :from-range :initform nil)
   (to-range :initarg :to-range :initform nil)
   (content :initarg :content :initform nil)
   (end :initarg :end :initform nil))
  "A hunk, as `magit-hunk-section'.")

(defun sw-git-test--numbered (old new lines)
  "Return LINES, those of a hunk from OLD and NEW, with their numbers.
OLD and NEW are its ranges, (START LENGTH)."
  (with-temp-buffer
    (insert (string-join lines "\n") "\n")
    (sw-magit-diff--annotate-hunk
     (sw-git-test-hunk :from-range old :to-range new
                       :content (point-min) :end (point-max))
     "%2d" "  " nil nil)
    (goto-char (point-min))
    (let (numbered)
      (while (not (eobp))
        ;; The numbers come after the sign, one overlay to a line
        (let ((overlays (overlays-in (point) (line-end-position))))
          (should (length= overlays 1))
          (should (= (overlay-start (car overlays)) (1+ (point))))
          (push (concat (substring-no-properties
                         (overlay-get (car overlays) 'before-string))
                        (buffer-substring (point) (line-end-position)))
                numbered))
        (forward-line 1))
      (nreverse numbered))))

(ert-deftest sw-git-test-hunk-line-numbers ()
  (should (equal (sw-git-test--numbered
                  '(8 4) '(9 4) '(" a" "-b" "-c" "+d" "+e" " f"))
                 '(" 8  9  a"
                   " 9    -b"
                   "10    -c"
                   "   10 +d"
                   "   11 +e"
                   "11 12  f"))))

(ert-deftest sw-git-test-hunk-line-numbers-without-a-final-newline ()
  ;; What git says of the line before is no line of the file
  (should (equal (sw-git-test--numbered
                  '(1 2) '(1 2)
                  '(" a"
                    "-b" "\\ No newline at end of file"
                    "+c" "\\ No newline at end of file"))
                 '(" 1  1  a"
                   " 2    -b"
                   "      \\ No newline at end of file"
                   "    2 +c"
                   "      \\ No newline at end of file"))))

(ert-deftest sw-git-test-hunk-max-line ()
  (should (= (sw-magit-diff--hunk-max-line
              (sw-git-test-hunk :from-range '(8 4) :to-range '(90 12)))
             102))
  ;; Those of a merge are skipped
  (should (zerop (sw-magit-diff--hunk-max-line
                  (sw-git-test-hunk :combined t :from-range '(8 4)
                                    :to-range '(9 4)))))
  (should (zerop (sw-magit-diff--hunk-max-line (sw-git-test-hunk)))))

;;; The ssh of Magit

(defun sw-git-test--ssh-arguments (&optional command)
  "Return the arguments git gives ssh in a repository, a line each.
COMMAND is the core.sshCommand of its config, none when nil."
  (sw-test-with-git-repo
    (when command
      (sw-test-git "config" "core.sshCommand" command))
    (sw-test-with-fake-program "ssh"
        ;; git first asks what kind of ssh it is, with -G
        (format "[ \"$1\" = -G ] || printf '%%s\\n' \"$@\" > %s; exit 1"
                (shell-quote-argument (expand-file-name "arguments")))
      (let ((process-environment
             (cons (concat "GIT_SSH_COMMAND=" sw-magit-ssh-command)
                   process-environment)))
        (call-process "git" nil nil nil "ls-remote" "ssh://host/a repo")))
    (with-temp-buffer
      (insert-file-contents "arguments")
      (split-string (buffer-string) "\n" t))))

(ert-deftest sw-git-test-ssh-command ()
  (let ((arguments (sw-git-test--ssh-arguments)))
    (should (member "ConnectTimeout=10" arguments))
    ;; IPv6 is left on
    (should-not (member "-4" arguments))
    ;; What git asks for is still one argument
    (should (equal (last arguments 2)
                   '("host" "git-upload-pack '/a repo'")))))

(ert-deftest sw-git-test-ssh-command-of-the-git-config ()
  (let ((arguments (sw-git-test--ssh-arguments "ssh -i '/keys/my work'")))
    (should (equal (seq-take arguments 2) '("-i" "/keys/my work")))
    (should-not (member "ConnectTimeout=10" arguments))
    (should (equal (last arguments 2)
                   '("host" "git-upload-pack '/a repo'")))))

(provide 'sw-git-test)
;;; sw-git-test.el ends here
