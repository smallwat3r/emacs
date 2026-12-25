;;; sw-programming-test.el --- Tests of sw-programming -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'python)
(require 'sw-test-helpers)

(declare-function sw-format-region "sw-programming" ())
(declare-function sw-python-toggle-fstring "sw-programming" ())
(declare-function sw-treesit-install-grammars "sw-programming" ())
(declare-function sw-treesit-remap-modes "sw-programming" ())
(declare-function sw-treesit-warn-missing-grammar "sw-programming" ())
(defvar sw-treesit--warned)
(defvar sw-treesit-grammars)
(defvar sw-treesit-remaps)

(sw-test-require 'sw-programming)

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

(ert-deftest sw-programming-test-format-region-of-c ()
  (sw-test-with-fake-program "clang-format" "sed 's/=/ = /'"
    (dolist (mode '(c-mode c-ts-mode c++-mode c++-ts-mode))
      (ert-info ((symbol-name mode))
        (with-temp-buffer
          (let ((transient-mark-mode t)
                (inhibit-message t))
            (insert "int a=1;\n")
            (setq major-mode mode)
            (push-mark (point-min) t t)
            (sw-format-region)
            (should (equal (buffer-string) "int a = 1;\n"))))))))

;;; Modes

(defmacro sw-programming-test--with-grammars (languages &rest body)
  "Run BODY with modes remapped as they are with the grammars of LANGUAGES."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'treesit-available-p) #'always)
             ((symbol-function 'treesit-language-available-p)
              (lambda (language &optional _) (memq language ,languages))))
     (let (major-mode-remap-alist)
       (sw-treesit-remap-modes)
       ,@body)))

(defun sw-programming-test--mode (file)
  "Return the mode FILE opens in."
  (major-mode-remap (assoc-default file auto-mode-alist #'string-match-p)))

(ert-deftest sw-programming-test-javascript-mode ()
  (sw-programming-test--with-grammars '(javascript)
    (dolist (file '("a.js" "a.jsx" "a.mjs" "a.cjs"))
      (ert-info (file)
        (should (eq (sw-programming-test--mode file) 'js-ts-mode))))
    ;; Scripts without an extension, by their #! line
    (should (eq (major-mode-remap
                 (assoc-default "node" interpreter-mode-alist #'string-match-p))
                'js-ts-mode))))

(ert-deftest sw-programming-test-plain-mode-without-a-grammar ()
  (sw-programming-test--with-grammars '(c json)
    (dolist (case '(("a.json" . json-ts-mode)
                    ("a.c" . c-ts-mode)
                    ;; Takes both, a header can be of either
                    ("a.h" . c-or-c++-mode)
                    ("a.py" . python-mode)
                    ("a.mjs" . js-mode)
                    ("a.sh" . sh-mode)))
      (ert-info ((car case))
        (should (eq (sw-programming-test--mode (car case)) (cdr case)))))))

(ert-deftest sw-programming-test-warns-once-of-a-missing-grammar ()
  (let (sw-treesit--warned warnings)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (sw-programming-test--with-grammars '(json)
        (dolist (case '((js-json-mode "/a.json") (python-mode "/a.py")
                        (python-mode "/b.py") (text-mode "/a.txt")
                        ;; Not the code blocks of an Org file
                        (ruby-mode nil)))
          (with-temp-buffer
            (setq major-mode (car case)
                  buffer-file-name (cadr case))
            (sw-treesit-warn-missing-grammar)
            (setq buffer-file-name nil)))))
    (should (length= warnings 1))
    (should (string-prefix-p "No grammar of python, " (car warnings)))))

(ert-deftest sw-programming-test-install-grammars ()
  (let ((there '(python))
        (inhibit-message t)
        installed)
    (cl-letf (((symbol-function 'treesit-available-p) #'always)
              ((symbol-function 'treesit-language-available-p)
               (lambda (language &optional _) (memq language there)))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (language &rest _)
                 (push language installed)
                 (unless (eq language 'ruby)
                   (push language there)))))
      (let (major-mode-remap-alist)
        (should (equal (sw-treesit-install-grammars)
                       (format "Installed %d grammar(s), failed: ruby"
                               (- (length sw-treesit-grammars) 2))))
        (should-not (memq 'python installed))
        (should (assq 'python-mode major-mode-remap-alist))
        (should (assq 'c-mode major-mode-remap-alist))
        (should-not (assq 'ruby-mode major-mode-remap-alist))))))

(ert-deftest sw-programming-test-go-mod-mode ()
  (dolist (case '(("/src/go.mod" . go-mod-ts-mode)
                  ("/src/main.go" . go-ts-mode)
                  ("/src/Lib.mod" . m2-mode)))
    (should (eq (assoc-default (car case) auto-mode-alist #'string-match-p)
                (cdr case)))))

(ert-deftest sw-programming-test-makefile-mode ()
  (dolist (case '(("/nowhere/Makefile" . makefile-gmake-mode)
                  ("/nowhere/Makefile.dev" . makefile-gmake-mode)
                  ;; Not all that is under a directory of that name
                  ("/nowhere/Makefile-demo/main.py" . python-mode)
                  ("/nowhere/Makefile.d/main.py" . python-mode)))
    (should (eq (assoc-default (car case) auto-mode-alist #'string-match-p)
                (cdr case)))))

(ert-deftest sw-programming-test-grammars-to-install ()
  (require 'treesit)
  (dolist (grammar sw-treesit-grammars)
    (ert-info ((symbol-name (car grammar)))
      ;; At a release, never at whatever is the latest
      (should (string-prefix-p "v" (nth 2 grammar)))
      (should (member grammar treesit-language-source-alist))))
  ;; None that a mode needs is left out
  (dolist (remap sw-treesit-remaps)
    (dolist (language (cddr remap))
      (should (assq language sw-treesit-grammars)))))

(provide 'sw-programming-test)
;;; sw-programming-test.el ends here
