;;; sw-tailscale-test.el --- Tests of sw-tailscale -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  A fake tailscale stands in for the real one,
;; and warns on standard error as the real one does when the client
;; and the daemon differ in version.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'sw-test-helpers)
(require 'sw-tailscale)

(defconst sw-tailscale-test--status
  "{\"Self\": {\"DNSName\": \"self.tail.ts.net.\"},
 \"Peer\": {
  \"key1\": {\"DNSName\": \"laptop.tail.ts.net.\", \"Online\": false,
           \"ExitNodeOption\": false, \"ExitNode\": false},
  \"key2\": {\"DNSName\": \"server.tail.ts.net.\", \"Online\": true,
           \"ExitNodeOption\": true, \"ExitNode\": true},
  \"key3\": {\"DNSName\": \"\", \"Online\": true,
           \"ExitNodeOption\": true, \"ExitNode\": false},
  \"key4\": {\"Online\": true},
  \"key5\": {\"DNSName\": \"phone.tail.ts.net.\", \"Online\": true,
           \"ExitNodeOption\": true, \"ExitNode\": false}}}"
  "What `tailscale status --json' prints, peers without a name among them.")

(defconst sw-tailscale-test--accounts
  "ID    Tailnet          Account
a1b2  example.com      me@example.com
c3d4  work.example     me@work.example*
"
  "What `tailscale switch --list' prints, the current account marked.")

(defun sw-tailscale-test--script ()
  "Return the script of the fake tailscale."
  (format "echo 'Warning: client version \"1.0\" != tailscaled server version \"1.2\"' >&2
case \"$1\" in
  status) cat <<'EOF'
%s
EOF
  ;;
  switch) cat <<'EOF'
%sEOF
  ;;
  *) exit 2 ;;
esac
"
          sw-tailscale-test--status sw-tailscale-test--accounts))

(defmacro sw-tailscale-test--with-fake (&rest body)
  "Run BODY with the fake tailscale."
  (declare (indent 0) (debug t))
  `(sw-test-with-fake-program "tailscale" (sw-tailscale-test--script)
     ,@body))

(ert-deftest sw-tailscale-test-call-leaves-out-standard-error ()
  (sw-test-with-fake-program "tailscale" "echo warning >&2; echo out; exit 3"
    (should (equal (sw-tailscale--call "status") '(3 . "out\n")))))

(ert-deftest sw-tailscale-test-devices-despite-a-warning ()
  (sw-tailscale-test--with-fake
    ;; Online first, those without a name left out
    (should (equal (sw-tailscale--devices)
                   '(("phone" . "phone")
                     ("server" . "server")
                     ("laptop (offline)" . "laptop"))))))

(ert-deftest sw-tailscale-test-exit-nodes ()
  (sw-tailscale-test--with-fake
    (should (equal (sw-tailscale--exit-nodes)
                   '(("server (current)" . "server")
                     ("phone" . "phone"))))))

(ert-deftest sw-tailscale-test-peers-of-broken-output ()
  (sw-test-with-fake-program "tailscale" "echo 'not json'"
    (let ((inhibit-message t))
      (should-not (sw-tailscale--peers)))))

(ert-deftest sw-tailscale-test-parse-accounts ()
  (should (equal (sw-tailscale--parse-accounts sw-tailscale-test--accounts)
                 '(("me@example.com (example.com)" . "a1b2")
                   ("me@work.example (work.example) (current)" . "c3d4"))))
  (should-not (sw-tailscale--parse-accounts "ID  Tailnet  Account\n")))

(ert-deftest sw-tailscale-test-accounts-from-the-cli ()
  (sw-tailscale-test--with-fake
    (let ((result (sw-tailscale--call "switch" "--list")))
      (should (zerop (car result)))
      (should (equal (mapcar #'cdr (sw-tailscale--parse-accounts (cdr result)))
                     '("a1b2" "c3d4"))))))

(ert-deftest sw-tailscale-test-login-url ()
  (let ((output "\nTo authenticate, visit:\n\n\thttps://login.example/a/1f\r\n"))
    (should (equal (sw-tailscale--login-url output)
                   "https://login.example/a/1f"))
    ;; Not the start of one, nor one tailscale mentions in passing
    (should-not (sw-tailscale--login-url (substring output 0 -4))))
  (should-not (sw-tailscale--login-url "See https://tailscale.com/s/x for more\n")))

(ert-deftest sw-tailscale-test-shows-the-login-link-while-it-waits ()
  ;; Goes on until it is killed, as `tailscale up' does until the login
  (sw-test-with-fake-program "tailscale"
      "echo 'To authenticate, visit:'; echo; echo '\thttps://login.example/a/1f'
exec sleep 60"
    (let* ((kill-ring nil)
           (interprogram-cut-function nil)
           (inhibit-message t)
           (process (sw-tailscale--run "up")))
      (unwind-protect
          (progn
            (with-timeout (5)
              (while (not kill-ring)
                (accept-process-output process 0.1)))
            (should (equal kill-ring '("https://login.example/a/1f")))
            (should (process-live-p process)))
        (delete-process process)))))

(provide 'sw-tailscale-test)
;;; sw-tailscale-test.el ends here
