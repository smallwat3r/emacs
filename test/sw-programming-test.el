;;; sw-programming-test.el --- Tests of sw-programming -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  The module is loaded with its packages
;; deferred, as the config does, and with use-package installing
;; nothing: the packages are not on the load path of the tests.

;;; Code:

(require 'ert)
(require 'python)
(require 'sw-test-helpers)
(require 'warnings)

(defvar use-package-always-defer)
(defvar use-package-ensure-function)
(declare-function sw-format-region "sw-programming" ())
(declare-function sw-python-toggle-fstring "sw-programming" ())

(let ((use-package-always-defer t)
      (use-package-ensure-function #'ignore)
      ;; Its :ensure recipes, of elpaca, mean nothing to use-package alone
      (warning-suppress-log-types (cons '(use-package)
                                        warning-suppress-log-types)))
  (require 'sw-programming))

(defun sw-programming-test--toggle (text)
  "Toggle the f-string at the | of TEXT, a line of Python.
Return the line after, or the message of the user error."
  (with-temp-buffer
    ;; Without the hooks of the config, pet's among them
    (let ((python-indent-guess-indent-offset nil))
      (delay-mode-hooks (python-mode)))
    (insert text)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (condition-case err
        (progn (sw-python-toggle-fstring)
               (buffer-string))
      (user-error (error-message-string err)))))

(ert-deftest sw-programming-test-toggle-fstring ()
  (dolist (case '(("x = \"a|b\"" . "x = f\"ab\"")
                  ("x = f\"a|b\"" . "x = \"ab\"")
                  ("x = F\"a|\"" . "x = \"a\"")
                  ("x = 'a|'" . "x = f'a'")
                  ;; Raw strings keep their r
                  ("x = r\"a|\"" . "x = rf\"a\"")
                  ("x = R\"a|\"" . "x = Rf\"a\"")
                  ("x = rf\"a|\"" . "x = r\"a\"")
                  ("x = fr\"a|\"" . "x = r\"a\"")
                  ("x = Rf\"a|\"" . "x = R\"a\"")
                  ("x = FR\"a|\"" . "x = R\"a\"")
                  ;; Triple quotes, wherever point is in them
                  ("x = \"\"\"a|\"\"\"" . "x = f\"\"\"a\"\"\"")
                  ("x = \"\"\"|a\"\"\"" . "x = f\"\"\"a\"\"\"")
                  ("x = f'''a|'''" . "x = '''a'''")
                  ;; The string at point, not the one before it
                  ("x = f\"a\" + \"b|\"" . "x = f\"a\" + f\"b\"")
                  ("f(\"a|\")" . "f(f\"a\")")))
    (ert-info ((car case))
      (should (equal (sw-programming-test--toggle (car case)) (cdr case))))))

(ert-deftest sw-programming-test-toggle-fstring-refuses ()
  (dolist (case '(("x = b\"a|\"" . "A b string cannot be an f-string")
                  ("x = Br\"a|\"" . "A Br string cannot be an f-string")
                  ("x = u\"a|\"" . "A u string cannot be an f-string")
                  ("x = t\"a|\"" . "A t string cannot be an f-string")
                  ("return\"a|\"" . "Not a string prefix: return")
                  ("x = 1 |+ 2" . "Not in a string")))
    (ert-info ((car case))
      (should (equal (sw-programming-test--toggle (car case)) (cdr case))))))

;;; Formatting a region

(defun sw-programming-test--python-buffer (text)
  "Fill the current buffer, in Python mode, with TEXT.
The region goes from the first | of TEXT to the second."
  (let ((python-indent-guess-indent-offset nil))
    (delay-mode-hooks (python-mode)))
  (insert text)
  (goto-char (point-min))
  (search-forward "|")
  (delete-char -1)
  (push-mark (point) t t)
  (search-forward "|")
  (delete-char -1))

(defun sw-programming-test--format (text)
  "Return TEXT with its region formatted, from its first | to its second.
The formatter puts spaces around each =, and as the real ones do ends
what it returns with a newline, and fails on what starts indented."
  (sw-test-with-fake-program "ruff"
      "awk '/^ / && NR == 1 { exit 2 } { gsub(/=/, \" = \"); print }'"
    (with-temp-buffer
      (let ((transient-mark-mode t)
            (inhibit-message t))
        (sw-programming-test--python-buffer text)
        (sw-format-region)
        (buffer-string)))))

(ert-deftest sw-programming-test-format-region ()
  (dolist (case '(("|a=1\nb=2\n|c=3\n" . "a = 1\nb = 2\nc=3\n")
                  ;; Not a line more when the region ends before a newline
                  ("|a=1\nb=2|\nc=3\n" . "a = 1\nb = 2\nc=3\n")
                  ("|a=1|" . "a = 1")
                  ;; Nor is the indentation it ends in lost
                  ("if x:\n|    a=1\n    |b=2\n" . "if x:\n    a = 1\n    b=2\n")
                  ;; Formatted as if it were not indented
                  ("if x:\n|    a=1\n\n      b=2\n|"
                   . "if x:\n    a = 1\n\n      b = 2\n")
                  ("if x:\n    |a=1|\n" . "if x:\n    a = 1\n")))
    (ert-info ((format "%S" (car case)))
      (should (equal (sw-programming-test--format (car case)) (cdr case))))))

(ert-deftest sw-programming-test-format-region-that-fails ()
  (sw-test-with-fake-program "ruff" "echo half; echo 'no good' >&2; exit 2"
    (with-temp-buffer
      (let ((transient-mark-mode t)
            (inhibit-message t))
        (sw-programming-test--python-buffer "|a=(\n|b=2\n")
        (should (equal (sw-format-region) "ruff failed: no good"))
        (should (equal (buffer-string) "a=(\nb=2\n"))))))

;;; Modes

(ert-deftest sw-programming-test-javascript-mode ()
  (dolist (file '("a.js" "a.jsx" "a.mjs" "a.cjs"))
    (ert-info (file)
      (let ((mode (assoc-default file auto-mode-alist #'string-match-p)))
        (should (eq (major-mode-remap mode) 'js-ts-mode)))))
  ;; Scripts without an extension, by their #! line
  (should (eq (major-mode-remap
               (assoc-default "node" interpreter-mode-alist #'string-match-p))
              'js-ts-mode)))

(ert-deftest sw-programming-test-go-mod-mode ()
  (dolist (case '(("/src/go.mod" . go-mod-ts-mode)
                  ("/src/main.go" . go-ts-mode)
                  ("/src/Lib.mod" . m2-mode)))
    (should (eq (assoc-default (car case) auto-mode-alist #'string-match-p)
                (cdr case)))))

(provide 'sw-programming-test)
;;; sw-programming-test.el ends here
