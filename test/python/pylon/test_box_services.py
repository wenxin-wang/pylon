"""Guile evaluation tests for (pylon services boxes)."""

import json
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = Path(__file__).resolve().parents[3]
GUIX_LOAD_PATH = REPO_ROOT / "src" / "guix"


def _eval_guix(expr: str) -> subprocess.CompletedProcess:
    with tempfile.NamedTemporaryFile("w", suffix=".scm", encoding="utf-8") as script:
        script.write(expr)
        script.flush()
        return subprocess.run(
            ["guix", "repl", "-L", str(GUIX_LOAD_PATH), "--", script.name],
            capture_output=True,
            text=True,
            check=False,
        )


@unittest.skipUnless(shutil.which("guix"), "guix not installed")
class BoxServicesGuileTest(unittest.TestCase):
    def test_primary_host_services_phase1_provisions_and_requirements(self):
        expr = r"""
(use-modules (gnu services)
             (gnu services shepherd)
             (gnu system accounts)
             (pylon services boxes)
             (ice-9 format))

(define acct
  (user-account
    (name "alice")
    (group "users")
    (home-directory "/home/alice")
    (supplementary-groups '("wheel" "log-readers"))))

(define svcs
  (pylon-host-services acct
                       #:uid 1000
                       #:host-ssh-uid 1000
                       #:listen "127.0.0.1:6768"
                       #:approvals? #t
                       #:agent-connect-boxes '("daily")
                       #:box-groups '("video")))

(define shepherd-svcs
  (apply append (map service-value svcs)))

(for-each
  (lambda (s)
    (format #t "~s|~s~%"
            (shepherd-service-provision s)
            (shepherd-service-requirement s)))
  shepherd-svcs)
"""
        proc = _eval_guix(expr)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        lines = [line for line in proc.stdout.splitlines() if "|" in line]
        parsed = {}
        for line in lines:
            prov, req = line.split("|", 1)
            parsed[prov] = req

        # Phase 1: old canonical name first, new alias second.
        self.assertIn("(paseo-host-v2 paseo-host)", parsed)
        self.assertEqual(
            parsed["(paseo-host-v2 paseo-host)"],
            "(user-processes networking guix-daemon)",
        )
        # Autostart keeps depending on old canonical name during Phase 1 + cgroups2 + host-ssh.
        self.assertIn("(pylon-boxes-autostart)", parsed)
        self.assertEqual(
            parsed["(pylon-boxes-autostart)"],
            "(paseo-host-v2 cgroups2-fs-owner pylon-host-ssh)",
        )
        # Auto-update must NOT depend on embedded guix-home-<user>.
        self.assertIn("(pylon-auto-update)", parsed)
        self.assertEqual(parsed["(pylon-auto-update)"], "(user-processes networking)")
        self.assertIn("(pylon-host-ssh)", parsed)
        self.assertIn("(pylon-approvals)", parsed)
        self.assertIn("(pylon-agent-connect)", parsed)

    def test_secondary_user_service_suffix_is_disjoint_and_rejects_host_ssh(self):
        expr = r"""
(use-modules (gnu services)
             (gnu services shepherd)
             (gnu system accounts)
             (pylon services boxes)
             (ice-9 format))

(define acct
  (user-account
    (name "bob")
    (group "users")
    (home-directory "/home/bob")))

(define svcs
  (pylon-host-services acct
                       #:uid 2011
                       #:listen "127.0.0.1:6769"
                       #:auto-update? #f
                       #:approvals? #t
                       #:agent-connect-boxes '("daily")
                       #:service-suffix "bob"))

(for-each
  (lambda (s)
    (format #t "~s|~s~%"
            (shepherd-service-provision s)
            (shepherd-service-requirement s)))
  (apply append (map service-value svcs)))
"""
        proc = _eval_guix(expr)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        lines = [line for line in proc.stdout.splitlines() if "|" in line]
        parsed = dict(line.split("|", 1) for line in lines)
        self.assertIn("(paseo-host-bob)", parsed)
        self.assertIn("(pylon-boxes-autostart-bob)", parsed)
        self.assertEqual(
            parsed["(pylon-boxes-autostart-bob)"],
            "(paseo-host-bob cgroups2-fs-owner)",
        )
        self.assertIn("(pylon-approvals-bob)", parsed)
        self.assertIn("(pylon-agent-connect-bob)", parsed)
        self.assertNotIn("(pylon-auto-update-bob)", parsed)

        # Reject host-ssh-uid + service-suffix.
        bad_ssh = _eval_guix(r"""
(use-modules (gnu system accounts) (pylon services boxes))
(pylon-host-services (user-account (name "bob") (group "users") (home-directory "/home/bob"))
                     #:uid 2011 #:host-ssh-uid 2011 #:service-suffix "bob")
""")
        self.assertNotEqual(bad_ssh.returncode, 0)

        # Reject reserved "v2" suffix (would collide with Phase 1 paseo-host-v2).
        bad_suffix = _eval_guix(r"""
(use-modules (gnu system accounts) (pylon services boxes))
(pylon-host-services (user-account (name "bob") (group "users") (home-directory "/home/bob"))
                     #:service-suffix "v2")
""")
        self.assertNotEqual(bad_suffix.returncode, 0)

        # Reject approvals without positive uid.
        bad_uid = _eval_guix(r"""
(use-modules (gnu system accounts) (pylon services boxes))
(pylon-host-services (user-account (name "bob") (group "users") (home-directory "/home/bob"))
                     #:approvals? #t)
""")
        self.assertNotEqual(bad_uid.returncode, 0)


if __name__ == "__main__":
    unittest.main()
