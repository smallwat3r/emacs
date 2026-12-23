;;; sw-test-helpers.el --- Shared helpers of the tests -*- lexical-binding: t -*-

;;; Commentary:
;; Temporary directories and git repositories for the tests, the
;; repositories cut off from the host's git config and from any
;; repository the tests run in, fake programs in place of the real
;; ones, a process that ends as the launcher of a Claude session, and
;; the loading of modules without their packages.

;;; Code:

(require 'ert)
(require 'warnings)

(defvar use-package-always-defer)
(defvar use-package-ensure-function)

(defun sw-test-require (module)
  "Load MODULE with its packages deferred, as the config does.
None is installed, they are not on the load path of the tests."
  (let ((use-package-always-defer t)
        (use-package-ensure-function #'ignore)
        ;; Its :ensure recipes, of elpaca, mean nothing to use-package alone
        (warning-suppress-log-types (cons '(use-package)
                                          warning-suppress-log-types)))
    (require module)))

(defconst sw-test-git-environment
  '("GIT_CONFIG_GLOBAL=/dev/null"
    "GIT_CONFIG_NOSYSTEM=1"
    ;; Unset, so that git never reaches the repository the tests are
    ;; run from, as they would be from one of its hooks
    "GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE" "GIT_OBJECT_DIRECTORY"
    "GIT_AUTHOR_NAME" "GIT_AUTHOR_EMAIL"
    "GIT_COMMITTER_NAME" "GIT_COMMITTER_EMAIL")
  "Entries of `process-environment' for the git of the tests.")

(defconst sw-test-host-identity "Host <host@example.com>"
  "The identity the repositories of `sw-test-with-git-repo' commit as.")

(defun sw-test-git (&rest args)
  "Run git with ARGS, return its output trimmed, signal an error if it fails."
  (with-temp-buffer
    (unless (zerop (apply #'call-process "git" nil t nil args))
      (error "git %s failed: %s" (string-join args " ") (buffer-string)))
    (string-trim (buffer-string))))

(defun sw-test-call-in-temp-dir (fn)
  "Call FN with `default-directory' a new directory, deleted after."
  (let* ((dir (file-name-as-directory (make-temp-file "sw-test-" t)))
         (default-directory dir))
    (unwind-protect
        (funcall fn)
      (delete-directory dir t))))

(defmacro sw-test-with-temp-dir (&rest body)
  "Run BODY with `default-directory' a new directory, deleted after."
  (declare (indent 0) (debug t))
  `(sw-test-call-in-temp-dir (lambda () ,@body)))

(defmacro sw-test-with-git-repo (&rest body)
  "Run BODY in a new git repository, deleted after.
Its git reads no config of the host, and commits as
`sw-test-host-identity'.  BODY runs only once the repository is
known to be the new one."
  (declare (indent 0) (debug t))
  `(sw-test-with-temp-dir
     (let ((process-environment (append sw-test-git-environment
                                        process-environment)))
       (sw-test-git "init" "-q")
       (unless (file-equal-p (sw-test-git "rev-parse" "--show-toplevel")
                             default-directory)
         (error "Not in the test repository: %s" default-directory))
       (sw-test-git "config" "user.name" "Host")
       (sw-test-git "config" "user.email" "host@example.com")
       ,@body)))

(defun sw-test-call-with-fake-program (name script fn)
  "Call FN with a program NAME first on `exec-path' and on PATH.
The program is a shell script, SCRIPT its body after #!/bin/sh, in a
new directory deleted after."
  (let ((dir (make-temp-file "sw-test-bin-" t)))
    (unwind-protect
        (let ((program (expand-file-name name dir)))
          (with-temp-file program
            (insert "#!/bin/sh\n" script))
          (set-file-modes program #o700)
          (let ((exec-path (cons dir exec-path))
                (process-environment
                 (cons (concat "PATH=" dir path-separator (getenv "PATH"))
                       process-environment)))
            (funcall fn)))
      (delete-directory dir t))))

(defmacro sw-test-with-fake-program (name script &rest body)
  "Run BODY with a program NAME, a shell SCRIPT, first on the paths.
See `sw-test-call-with-fake-program'."
  (declare (indent 2) (debug t))
  `(sw-test-call-with-fake-program ,name ,script (lambda () ,@body)))

;;; The launcher of a Claude session

(defconst sw-test-launcher-report "claude-airlock: told to end"
  "What the process of `sw-test-start-launcher' says when it gets SIGTERM.")

(defun sw-test-start-launcher (buffer)
  "Start a stand-in for the launcher of a Claude session in BUFFER.
Return its process, once it is ready for SIGTERM: it then says
`sw-test-launcher-report' and exits, as the launcher ends a session."
  (let ((process (make-process
                  :name "sw-test-launcher"
                  :buffer buffer
                  :command (list "sh" "-c"
                                 (format "trap 'echo \"%s\"; exit 0' TERM
echo up; while :; do sleep 0.05; done" sw-test-launcher-report))
                  :connection-type 'pipe
                  :noquery t
                  :sentinel #'ignore)))
    (while (and (process-live-p process)
                (zerop (buffer-size buffer)))
      (accept-process-output process 0.1))
    process))

(defun sw-test-launcher-told-p (process)
  "Non-nil if PROCESS, of `sw-test-start-launcher', was told to end.
Waits for it to exit, and for what it said to reach its buffer: nil
too when that buffer was killed before."
  (with-timeout (5 nil)
    (while (process-live-p process)
      (accept-process-output process 0.1)))
  (when-let* ((buffer (process-buffer process))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (string-search sw-test-launcher-report (buffer-string)))))

(provide 'sw-test-helpers)
;;; sw-test-helpers.el ends here
