;;; sw-ivpn-test.el --- Tests of sw-ivpn -*- lexical-binding: t -*-

;;; Commentary:
;; Run with `make test'.  A fake ivpn stands in for the real one.

;;; Code:

(require 'ert)
(require 'sw-test-helpers)
(require 'sw-ivpn)

(ert-deftest sw-ivpn-test-servers ()
  (sw-test-with-fake-program "ivpn"
      "[ \"$*\" = 'servers -p wg' ] || exit 2
cat <<'EOF'
PROTOCOL  | LOCATION          | CITY      | COUNTRY     | ISP
WireGuard | nl1.wg.ivpn.net   | Amsterdam | Netherlands | Datapacket
WireGuard | short | line
WireGuard | ch1.wg.ivpn.net   | Zurich    | Switzerland | M247
EOF
"
    ;; The header and the line with too few columns are left out
    (should (equal (sw-ivpn--servers)
                   '(("nl1.wg.ivpn.net  Amsterdam  Netherlands  Datapacket"
                      . "nl1.wg.ivpn.net")
                     ("ch1.wg.ivpn.net  Zurich  Switzerland  M247"
                      . "ch1.wg.ivpn.net"))))))

(ert-deftest sw-ivpn-test-no-servers ()
  (sw-test-with-fake-program "ivpn" "exit 0"
    (should-not (sw-ivpn--servers))))

(provide 'sw-ivpn-test)
;;; sw-ivpn-test.el ends here
