;;; sw-compile-check.el --- Byte-compile each file on its own -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make compile'.  Each file of lisp/ and test/ is compiled
;; in a fresh Emacs, which loads early-init.el and nothing else of the
;; config, so that a module that uses another without requiring it is
;; found out: the compiler warns about a function or a variable of
;; sw- it does not know.  The packages are not on the load path, the
;; warnings about their symbols are expected and left out.  A file
;; fails on an error, or on a warning that names an sw- symbol.  The
;; .elc files go to a temporary directory, removed once done, so that
;; none is left next to the sources to shadow them.

;;; Code:

(require 'bytecomp)
(require 'pcase)
(require 'seq)

(defconst sw-compile-check--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "The root of the config, the parent of test/.")

(defun sw-compile-check--files ()
  "Return the files to compile, those of lisp/ and test/."
  (mapcan (lambda (dir)
            (directory-files (expand-file-name dir sw-compile-check--root)
                             t "\\`[^.].*\\.el\\'"))
          '("lisp" "test")))

(defun sw-compile-check-file (file)
  "Compile FILE, with the .elc written to a temporary directory.
For the fresh Emacs of each file, exits with 0 if FILE compiled and
1 if not."
  ;; early-init.el clears it until the end of startup, which a batch
  ;; Emacs never reaches
  (when (boundp 'sw-file-name-handler-alist)
    (setq file-name-handler-alist sw-file-name-handler-alist))
  (setq text-quoting-style 'grave)
  (let* ((dir (make-temp-file "sw-compile-" t))
         (byte-compile-dest-file-function
          (lambda (source)
            (expand-file-name (concat (file-name-base source) ".elc") dir)))
         (compiled nil))
    (unwind-protect
        (setq compiled (byte-compile-file file))
      (delete-directory dir t))
    (kill-emacs (if compiled 0 1))))

(defun sw-compile-check--compile (file)
  "Compile FILE in a fresh Emacs.  Return (EXIT-CODE . OUTPUT)."
  (with-temp-buffer
    (let ((code (call-process
                 (expand-file-name invocation-name invocation-directory)
                 nil t nil
                 "-Q" "--batch"
                 "-L" (expand-file-name "lisp" sw-compile-check--root)
                 "-L" (expand-file-name "test" sw-compile-check--root)
                 "-l" (expand-file-name "early-init.el" sw-compile-check--root)
                 "-l" (expand-file-name "test/sw-compile-check.el"
                                        sw-compile-check--root)
                 "--eval" (format "(sw-compile-check-file %S)" file))))
      (cons code (buffer-string)))))

(defun sw-compile-check--problems (output)
  "Return the lines of OUTPUT, of the compiler, that make a file fail.
Its errors, and its warnings that name a symbol of sw-."
  (seq-filter (lambda (line)
                (or (string-match-p "\\bError: " line)
                    (string-match-p "\\bWarning: .*`sw-" line)))
              (split-string output "\n" t)))

(defun sw-compile-check-batch ()
  "Compile every file in a fresh Emacs of its own, and report.
Exits with 0 if all of them compiled without a problem, 1 if not."
  (let ((failed 0)
        (files (sw-compile-check--files)))
    (dolist (file files)
      (pcase-let* ((`(,code . ,output) (sw-compile-check--compile file))
                   (problems (sw-compile-check--problems output))
                   (name (file-relative-name file sw-compile-check--root)))
        (if (and (eq code 0) (null problems))
            (message "%-36s ok" name)
          (setq failed (1+ failed))
          (message "%-36s FAILED" name)
          (dolist (line (or problems (split-string output "\n" t)))
            (message "  %s" line)))))
    (message "%d of %d files failed" failed (length files))
    (kill-emacs (if (zerop failed) 0 1))))

(provide 'sw-compile-check)
;;; sw-compile-check.el ends here
