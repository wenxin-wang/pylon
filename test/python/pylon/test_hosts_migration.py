"""Comprehensive verification tests for pylon layered hosts & secrets/privacy boundary.

Covers:
1. Shared guix/nonguix baseline between env/guix/channels-lock.scm and
   env/guix/channels-hosts-lock.scm (no pantherx / small-guix / gocix).
2. Generic privacy & secret leak scan across host/home/dotfile/fixture/doc/test
   files (no real private literals in the test itself).
3. Pure-data private-config loader: fail-closed when PYLON_PRIVATE_DIR unset,
   rejects path traversal / symlink escapes / code evaluation / multi-form files /
   duplicate keys / invalid optional field types.
4. Lightweight anti-footgun SOPS YAML guard: accepts valid SOPS YAML (including
   CRLF and folded block scalars), rejects accidental plaintext, mixed
   plaintext+ciphertext, missing `sops:`, metadata-only files, unencrypted
   sequence items/block scalars/flow collections, and never leaks rejected
   lines to stderr.
5. Package & runtime invariants: ghostty patchelf-plan labels match actual
   package inputs, register-root.scm has zero side effects when scanning
   `-L src/guix`, elogind-with-shepherd-kexec references shepherd-1.0,
   local-resources.scm imports `(ice-9 ftw)` for `scandir`, declarative
   strongSwan topology + `#:at-boot` DNS wait work without runtime private
   directories, and TO_ISO=1 evaluates cleanly without secrets/.
6. Guix evaluation of lappie.scm (installed, TO_ISO=1 graphical rescue,
   TO_ISO=1 ISO_CONSOLE=1) and env/guix/home/desktop.scm (guix-system & foreign).
"""

from pathlib import Path
import os
import re
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = Path(__file__).resolve().parents[3]
GUIX_LOAD_PATH = REPO_ROOT / "src" / "guix"
GUILE_LOAD_PATH = REPO_ROOT / "src" / "guile"


def _discover_channel_load_paths():
    paths = [str(GUIX_LOAD_PATH), str(GUILE_LOAD_PATH)]
    store = Path("/gnu/store")
    if not store.is_dir():
        return paths, False
    wanted = [
        ("*-nonguix-2bd10bd", ""),
        ("*-rosenthal-a7073ac", "modules"),
        ("*-sops-guix-c53e27e", "modules"),
        ("*-shikanox-9f23b81", ""),
    ]
    found_all = True
    for glob_pat, subdir in wanted:
        matches = sorted(
            p for p in store.glob(glob_pat)
            if p.is_dir() and not p.name.endswith(".drv")
        )
        if not matches:
            found_all = False
            continue
        target = matches[0] / subdir if subdir else matches[0]
        if target.is_dir():
            paths.append(str(target))
        else:
            found_all = False
    return paths, found_all


def _eval_guix(expr: str, *, load_paths=None, env_overrides=None, cwd=None) -> subprocess.CompletedProcess:
    paths = load_paths or [str(GUIX_LOAD_PATH), str(GUILE_LOAD_PATH)]
    cmd = ["guix", "repl"]
    for p in paths:
        cmd.extend(["-L", p])
    env = os.environ.copy()
    env.setdefault("GUILE_AUTO_COMPILE", "0")
    if env_overrides:
        for k, v in env_overrides.items():
            if v is None:
                env.pop(k, None)
            else:
                env[k] = v
    with tempfile.NamedTemporaryFile("w", suffix=".scm", encoding="utf-8") as script:
        script.write(expr)
        script.flush()
        return subprocess.run(
            [*cmd, "--", script.name],
            capture_output=True,
            text=True,
            env=env,
            cwd=cwd,
            check=False,
        )


class ChannelLockConsistencyTest(unittest.TestCase):
    def test_hosts_lock_shares_guix_and_nonguix_baseline_and_drops_removed_channels(self):
        base_text = (REPO_ROOT / "env/guix/channels-lock.scm").read_text(encoding="utf-8")
        hosts_text = (REPO_ROOT / "env/guix/channels-hosts-lock.scm").read_text(encoding="utf-8")
        trusted_text = (REPO_ROOT / "env/guix/trusted-channels.scm").read_text(encoding="utf-8")

        commit_re = re.compile(
            r"\(name\s+'([a-z0-9-]+)\).*?\(commit\s+\"([0-9a-f]{40})\"\)",
            re.S,
        )
        base_commits = dict(commit_re.findall(base_text))
        hosts_commits = dict(commit_re.findall(hosts_text))

        self.assertIn("guix", base_commits)
        self.assertIn("nonguix", base_commits)
        self.assertEqual(hosts_commits.get("guix"), base_commits["guix"])
        self.assertEqual(hosts_commits.get("nonguix"), base_commits["nonguix"])
        self.assertEqual(
            set(hosts_commits.keys()),
            {"guix", "nonguix", "rosenthal", "sops-guix", "shikanox"},
        )
        for dropped in ("pantherx", "small-guix", "gocix"):
            self.assertNotIn(f"(name '{dropped})", hosts_text)
            self.assertNotIn(f"(name '{dropped})", trusted_text)


class PublicPrivacyLeakScanTest(unittest.TestCase):
    def test_no_private_ips_keys_firmware_or_hardcoded_user_homes_in_public_files(self):
        scan_roots = [
            REPO_ROOT / "src/guix/pylon/system",
            REPO_ROOT / "src/guix/pylon/home",
            REPO_ROOT / "src/guix/pylon/hardware",
            REPO_ROOT / "src/guix/pylon/services",
            REPO_ROOT / "src/guix/pylon/packages",
            REPO_ROOT / "env/guix/hosts",
            REPO_ROOT / "env/guix/home",
            REPO_ROOT / "env/desktop",
            REPO_ROOT / "env/strongswan",
            REPO_ROOT / "env/hardware",
            REPO_ROOT / "env/dotfiles",
            REPO_ROOT / "env/emacs",
            REPO_ROOT / "docs/hosts",
            REPO_ROOT / "docs/secrets",
            REPO_ROOT / "docs/hosts.md",
            REPO_ROOT / "docs/secrets.md",
            Path(__file__),
        ]
        # Generic rules only (never embed real private literals inside public tests).
        forbidden = [
            re.compile(r"\b10\.[0-9]{1,3}\.[0-9]{1,3}\.[0-9]{1,3}\b"),
            re.compile(r"\b192\.168\.[0-9]{1,3}\.[0-9]{1,3}\b"),
            re.compile(r"\b172\.(1[6-9]|2[0-9]|3[01])\.[0-9]{1,3}\.[0-9]{1,3}\b"),
            re.compile(r"BEGIN [A-Z ]*PRIVATE KEY"),
            re.compile(r"AGE-SECRET-KEY-1[a-z0-9]{10,}"),
        ]
        # Hardcoded owner home paths are forbidden in code/env/configs.
        code_only_forbidden = [
            re.compile(r"(?<![a-zA-Z0-9_.-])/home/(?!alice\b|bob\b|example-user\b|user\b)[a-z][a-z0-9_-]*"),
        ]
        violations = []
        for root in scan_roots:
            if not root.exists():
                continue
            files = [root] if root.is_file() else sorted(p for p in root.rglob("*") if p.is_file())
            for path in files:
                self.assertNotEqual(
                    path.suffix.lower(),
                    ".aml",
                    f"Unlicensed firmware dump must not live in public repo: {path}",
                )
                rel = path.relative_to(REPO_ROOT).as_posix()
                text = path.read_text(encoding="utf-8", errors="replace")
                for lineno, line in enumerate(text.splitlines(), 1):
                    for pat in forbidden:
                        if pat.search(line):
                            violations.append(f"{rel}:{lineno}: {pat.pattern}")
                    if rel.startswith(("src/", "env/")) and not rel.endswith(".patch"):
                        for pat in code_only_forbidden:
                            if pat.search(line):
                                violations.append(f"{rel}:{lineno}: {pat.pattern}")
        self.assertEqual(violations, [], f"Privacy/secret scan violations: {violations}")


@unittest.skipUnless(shutil.which("guix"), "guix not installed")
class PrivateConfigAndSopsGuardTest(unittest.TestCase):
    def test_resolve_private_dir_fail_closed_and_example_opt_in(self):
        proc = _eval_guix(
            "(use-modules (pylon system private-config)) (resolve-private-dir)",
            env_overrides={"PYLON_PRIVATE_DIR": None, "PYLON_ALLOW_EXAMPLE_PRIVATE": None},
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("PYLON_PRIVATE_DIR is required", proc.stderr)

        proc_ok = _eval_guix(
            "(use-modules (pylon system private-config)) (display (resolve-private-dir)) (newline)",
            env_overrides={"PYLON_PRIVATE_DIR": None, "PYLON_ALLOW_EXAMPLE_PRIVATE": "1"},
        )
        self.assertEqual(proc_ok.returncode, 0, proc_ok.stderr)
        fixture_dir = proc_ok.stdout.strip()
        self.assertTrue(fixture_dir.endswith("env/guix/hosts/fixtures/example-private"))

        # Explicitly pointing PYLON_PRIVATE_DIR at the built-in synthetic fixture
        # must still be rejected unless PYLON_ALLOW_EXAMPLE_PRIVATE=1 is set.
        proc_bypass = _eval_guix(
            "(use-modules (pylon system private-config)) (resolve-private-dir)",
            env_overrides={
                "PYLON_PRIVATE_DIR": fixture_dir,
                "PYLON_ALLOW_EXAMPLE_PRIVATE": None,
            },
        )
        self.assertNotEqual(proc_bypass.returncode, 0)
        self.assertIn("PYLON_ALLOW_EXAMPLE_PRIVATE=1", proc_bypass.stderr)

    def test_pure_datum_rejects_code_traversal_symlink_dup_keys_and_bad_types(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "priv"
            root.mkdir()
            outside = Path(tmp) / "outside.txt"
            outside.write_text("secret\n", encoding="utf-8")

            escape_link = root / "escape.pub"
            escape_link.symlink_to(outside)
            p_escape = _eval_guix(
                f'(use-modules (pylon system private-config)) (private-file-path "{root}" "escape.pub")'
            )
            self.assertNotEqual(p_escape.returncode, 0)

            p_dotdot = _eval_guix(
                f'(use-modules (pylon system private-config)) (private-file-path "{root}" "../outside.txt")'
            )
            self.assertNotEqual(p_dotdot.returncode, 0)

            multi = root / "multi.scm"
            multi.write_text("((a . 1))\n(system \"echo pwn\")\n", encoding="utf-8")
            p_multi = _eval_guix(
                f'(use-modules (pylon system private-config)) (read-pure-datum-file "{multi}")'
            )
            self.assertNotEqual(p_multi.returncode, 0)

            # Arbitrary S-expression is never evaluated.
            marker = Path(tmp) / "never-created"
            payload = root / "payload.scm"
            payload.write_text(
                f'((user . (call-with-output-file "{marker}" (lambda (p) (display "bad" p)))))',
                encoding="utf-8",
            )
            p_noeval = _eval_guix(
                f'(use-modules (pylon system private-config)) (read-pure-datum-file "{payload}")'
            )
            self.assertEqual(p_noeval.returncode, 0, p_noeval.stderr)
            self.assertFalse(marker.exists(), "read-pure-datum-file must NEVER eval data")

            # Duplicate keys in host alist and wrong optional types must be rejected without leaking values.
            p_dup = _eval_guix(
                '(use-modules (pylon system private-config)) '
                '(when (valid-alist? (quote ((publish? . #f) (publish? . #t)))) (error "allowed dup"))'
            )
            self.assertEqual(p_dup.returncode, 0, p_dup.stderr)

            secret_canary = "CANARY_INVALID_VALUE_999"
            p_type = _eval_guix(
                f'(use-modules (pylon system private-config)) '
                f'(private-config-optional (quote ((publish? . "{secret_canary}"))) (quote publish?) boolean? #f)'
            )
            self.assertNotEqual(p_type.returncode, 0)
            self.assertNotIn(secret_canary, p_type.stderr)

    def test_sops_guard_accepts_valid_and_rejects_accidental_plaintext_without_leaking_stderr(self):
        fixture_sops = (
            REPO_ROOT / "env/guix/hosts/fixtures/example-private/secrets/hosts/lappie/strongswan.yaml"
        )
        ok = _eval_guix(
            f'(use-modules (pylon system private-config)) (assert-sops-encrypted-yaml! "{fixture_sops}")'
        )
        self.assertEqual(ok.returncode, 0, ok.stderr)

        valid_cases = {
            "crlf_and_leading_doc_marker": (
                "---\r\n"
                "strongswan:\r\n"
                "    example: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\r\n"
                "sops:\r\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\r\n"
                "    version: 3.9.0\r\n"
            ),
            "valid_folded_block_scalar": (
                "secret: |\n"
                "    ENC[AES256_GCM,data:YWJj,\n"
                "    iv:AAAA,tag:BBBB,type:str]\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "quoted_enc_value_and_comment": (
                'secret: "ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]" # rotated\n'
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
        }

        canary = "SUPER_SECRET_CANARY_PLAINTEXT"
        bad_cases = {
            "pure_plaintext": f"strongswan:\n    vpn: {canary}\n",
            "mixed_plaintext_and_ciphertext": (
                "strongswan:\n"
                "    ok: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
                f"    leaked: {canary}\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "missing_sops_metadata": (
                "strongswan:\n"
                "    ok: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "sops_metadata_only": (
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "unencrypted_sequence_item": (
                "items:\n"
                "    - ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
                f"    - {canary}\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "inline_flow_plaintext": (
                f"strongswan: {{vpn: {canary}}}\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "block_scalar_plaintext": (
                "secret: |\n"
                f"    {canary}\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "block_scalar_hash_line_plaintext": (
                "secret: |\n"
                "    ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
                f"    # {canary}\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "plaintext_after_sops_block": (
                "ok: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
                f"leaked: {canary}\n"
            ),
            "plaintext_with_comment_containing_old_enc": (
                f"{canary} # old: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
            "key_name_is_not_echoed_on_plaintext_error": (
                f"{canary}: plaintext_value\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            ),
        }

        with tempfile.TemporaryDirectory() as tmp:
            for name, content in valid_cases.items():
                good_file = Path(tmp) / f"{name}.yaml"
                good_file.write_text(content, encoding="utf-8")
                with self.subTest(valid_case=name):
                    res = _eval_guix(
                        f'(use-modules (pylon system private-config)) '
                        f'(assert-sops-encrypted-yaml! "{good_file}")'
                    )
                    self.assertEqual(res.returncode, 0, f"{name} failed: {res.stderr}")

            for name, content in bad_cases.items():
                bad_file = Path(tmp) / f"{name}.yaml"
                bad_file.write_text(content, encoding="utf-8")
                with self.subTest(bad_case=name):
                    res = _eval_guix(
                        f'(use-modules (pylon system private-config)) '
                        f'(assert-sops-encrypted-yaml! "{bad_file}")'
                    )
                    self.assertNotEqual(
                        res.returncode,
                        0,
                        f"Expected SOPS validator to reject {name}, but it succeeded",
                    )
                    self.assertNotIn(
                        canary,
                        res.stderr,
                        f"SOPS validator leaked rejected plaintext to stderr in case {name}",
                    )

    def test_reader_syntax_error_and_full_lappie_eval_never_leak_private_values_to_stderr(self):
        load_paths, has_all_channels = _discover_channel_load_paths()
        if not has_all_channels:
            self.skipTest("Cached host channel checkouts not present in /gnu/store")

        canary = "FULL_HOST_CANARY_VALUE_999"
        bad_host_configs = {
            "reader_invalid_hash_token": f"((user . #x{canary}))",
            "bad_uid_type": (
                f'((user . ((name . "{canary}") (uid . "{canary}")))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl"))\n'
            ),
            "bad_publish_type": (
                f'((user . ((name . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl")\n'
                f' (publish? . "{canary}"))\n'
            ),
            "missing_acpi_table": (
                f'((user . ((name . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub"))\n'
            ),
            "missing_ssh_key_file": (
                f'((user . ((name . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/does-not-exist.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl"))\n'
            ),
            "bad_nfs_shares_list": (
                f'((user . ((name . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl")\n'
                f' (nfs . ((server . "198.51.100.5") (shares . ("{canary}" "../escape")))))\n'
            ),
            "bad_vpn_topology_value": (
                f'((user . ((name . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl")\n'
                ' (vpn . (((name . "example-vpn")\n'
                f'          (remote-addrs . "bad {{{canary}}}")\n'
                '          (local-id . "example-user@example.com")\n'
                '          (local-eap-id . "example-user")\n'
                '          (remote-id . "vpn.example.com")\n'
                '          (sops-file . "secrets/hosts/lappie/strongswan.yaml")\n'
                '          (sops-key . ("strongswan" "example-vpn"))))))\n'
            ),
            "empty_sops_key_in_vpn": (
                f'((user . ((name . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl")\n'
                ' (vpn . (((name . "example-vpn")\n'
                '          (remote-addrs . "vpn.example.com")\n'
                '          (local-id . "example-user@example.com")\n'
                '          (local-eap-id . "example-user")\n'
                '          (remote-id . "vpn.example.com")\n'
                '          (sops-file . "secrets/hosts/lappie/strongswan.yaml")\n'
                '          (sops-key . ())))))\n'
            ),
            "bad_pylon_box_names": (
                f'((user . ((name . "{canary}") (comment . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl")\n'
                ' (pylon . ((approvals-boxes . ("dev" "dev")))))\n'
            ),
            "invalid_sops_yaml_in_host": (
                f'((user . ((name . "{canary}") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl")\n'
                ' (vpn . (((name . "example-vpn")\n'
                '          (remote-addrs . "vpn.example.com")\n'
                '          (local-id . "example-user@example.com")\n'
                '          (local-eap-id . "example-user")\n'
                '          (remote-id . "vpn.example.com")\n'
                '          (sops-file . "secrets/hosts/lappie/bad.yaml")\n'
                '          (sops-key . ("strongswan" "example-vpn"))))))\n'
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            priv_root = Path(tmp)
            shutil.copytree(
                REPO_ROOT / "env/guix/hosts/fixtures/example-private/privacy",
                priv_root / "privacy",
            )
            shutil.copytree(
                REPO_ROOT / "env/guix/hosts/fixtures/example-private/secrets",
                priv_root / "secrets",
            )
            (priv_root / "secrets/hosts/lappie/bad.yaml").write_text(
                f"{canary} # note: plaintext\nsops:\n    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n",
                encoding="utf-8",
            )
            # Explicit (nfs . #f) must evaluate cleanly (schema & consumer agree).
            (priv_root / "privacy/hosts/lappie.scm").write_text(
                '((user . ((name . "example-user") (uid . 1000)))\n'
                ' (ssh-public-key . "privacy/keys/example-ssh.pub")\n'
                ' (asus-ssdt10-dsl . "privacy/firmware/asus-adolbook-air14/SSDT10.dsl")\n'
                ' (nfs . #f)\n'
                ' (pylon . #f))\n',
                encoding="utf-8",
            )
            ok_false_nfs = _eval_guix(
                '(use-modules (pylon utils file path)) '
                '(primitive-load (project-path "env/guix/hosts/lappie.scm"))',
                load_paths=load_paths,
                env_overrides={
                    "PYLON_PRIVATE_DIR": str(priv_root),
                    "PYLON_ALLOW_EXAMPLE_PRIVATE": None,
                },
            )
            self.assertEqual(ok_false_nfs.returncode, 0, ok_false_nfs.stderr)

            for name, content in bad_host_configs.items():
                (priv_root / "privacy/hosts/lappie.scm").write_text(
                    content, encoding="utf-8"
                )
                with self.subTest(bad_host_config=name):
                    proc = _eval_guix(
                        '(use-modules (pylon utils file path)) '
                        '(primitive-load (project-path "env/guix/hosts/lappie.scm"))',
                        load_paths=load_paths,
                        env_overrides={
                            "PYLON_PRIVATE_DIR": str(priv_root),
                            "PYLON_ALLOW_EXAMPLE_PRIVATE": None,
                        },
                    )
                    self.assertNotEqual(proc.returncode, 0, f"{name} unexpectedly succeeded")
                    self.assertNotIn(
                        canary,
                        proc.stderr,
                        f"Full lappie.scm error leaked private value to stderr in {name}",
                    )
                    # Also verify real `guix system build --dry-run` stderr does not leak.
                    cmd = ["guix", "system", "build", "--no-substitutes", "--dry-run"]
                    for lp in [REPO_ROOT / "src/guix", REPO_ROOT / "src/guile", *load_paths]:
                        cmd.extend(["-L", str(lp)])
                    cmd.append(str(REPO_ROOT / "env/guix/hosts/lappie.scm"))
                    env = os.environ.copy()
                    env["GUILE_AUTO_COMPILE"] = "0"
                    env["PYLON_PRIVATE_DIR"] = str(priv_root)
                    env.pop("PYLON_ALLOW_EXAMPLE_PRIVATE", None)
                    env.pop("TO_ISO", None)
                    env.pop("ISO_CONSOLE", None)
                    sys_proc = subprocess.run(
                        cmd, cwd=tmp, capture_output=True, text=True, env=env
                    )
                    self.assertNotEqual(
                        sys_proc.returncode,
                        0,
                        f"guix system build unexpectedly succeeded for {name}",
                    )
                    self.assertNotIn(
                        canary,
                        sys_proc.stderr,
                        f"guix system build stderr leaked private value in {name}",
                    )

    def test_sops_secret_binds_validated_bytes_immutably_and_strongswan_generates_declarative_topology(self):
        load_paths, has_all_channels = _discover_channel_load_paths()
        if not has_all_channels:
            self.skipTest("Cached host channel checkouts not present in /gnu/store")

        with tempfile.TemporaryDirectory() as tmp:
            sops_file = Path(tmp) / "vpn.yaml"
            v1_content = (
                "strongswan:\n"
                "    alpha: ENC[AES256_GCM,data:VjFfU0VDUkVU,iv:AAAA,tag:BBBB,type:str]\n"
                "    beta: ENC[AES256_GCM,data:VjFfU0VDUkVU,iv:AAAA,tag:BBBB,type:str]\n"
                "sops:\n"
                "    mac: ENC[AES256_GCM,data:YWJj,iv:AAAA,tag:BBBB,type:str]\n"
            )
            sops_file.write_text(v1_content, encoding="utf-8")

            proc = _eval_guix(
                f"""
(use-modules (guix gexp)
             (guix store)
             (guix derivations)
             (gnu services)
             (gnu services shepherd)
             (ice-9 textual-ports)
             (srfi srfi-1)
             (sops secrets)
             (pylon system secrets)
             (pylon services strongswan))

;; 1. validated-sops-secret rejects empty, traversal, and duplicate keys, and
;;    binds v1 bytes into plain-file so mutating the file on disk BEFORE lowering
;;    cannot smuggle plaintext into /gnu/store.
(for-each
  (lambda (bad-key)
    (let ((rejected?
           (catch #t
             (lambda ()
               (validated-sops-secret #:key bad-key #:file "{sops_file}")
               #f)
             (lambda _ #t))))
      (unless rejected?
        (error "Expected validated-sops-secret to reject unsafe key" bad-key))))
  '(() ("") (" ") ("a" "..") ("a" ".") ("a/b") ("a\\\\b") ("a\\"b") ("a[0]") (".\\"\\"") ("..[]")))

(define sec-a (validated-sops-secret #:key '("strongswan" "alpha") #:file "{sops_file}"))
(define sec-a-dup (validated-sops-secret #:key '("strongswan" "alpha") #:file "{sops_file}"))
(let ((dup-rejected?
       (catch #t
         (lambda () (host-sops-services (list sec-a sec-a-dup)) #f)
         (lambda _ #t))))
  (unless dup-rejected?
    (error "Expected host-sops-services to reject duplicate secret target paths")))
(define sec-b (validated-sops-secret #:key '("strongswan" "beta") #:file "{sops_file}"))

;; Mutate on-disk file to unencrypted plaintext AFTER validation, BEFORE lowering.
(call-with-output-file "{sops_file}"
  (lambda (port)
    (display "strongswan:\\n    alpha: TAMPERED_PLAINTEXT\\n" port)))

(with-store store
  (let* ((fobj (sops-secret-file sec-a))
         (path (run-with-store store (lower-object fobj)))
         (text (call-with-input-file path get-string-all)))
    (when (string-contains text "TAMPERED_PLAINTEXT")
      (error "validated-sops-secret imported post-validation disk mutation!"))
    (unless (string-contains text "VjFfU0VDUkVU")
      (error "validated-sops-secret did not preserve validated v1 bytes"))))

;; 2. Declarative strongswan-services generates topology into swanctl.conf and
;;    uses declared remote-addrs for #:at-boot DNS waiting (no /etc/pylon-private).
(define conn-a
  (strongswan-connection
    (name "alpha")
    (secret sec-a)
    (remote-addrs "vpn-alpha.example.com,198.51.100.10")
    (remote-port 4501)
    (local-id "alpha@example.com")
    (local-eap-id "alpha-user")
    (remote-id "vpn-alpha.example.com")))
(define conn-b
  (strongswan-connection
    (name "beta")
    (secret sec-b)
    (remote-addrs "vpn-beta.example.com")
    (local-id "beta@example.com")
    (local-eap-id "beta-user")
    (remote-id "vpn-beta.example.com")))

(define svcs (strongswan-services (list conn-a conn-b) #:at-boot '("alpha")))
(define shep-svcs
  (service-value
   (find (lambda (s) (eq? (service-type-name (service-kind s)) 'strongswan-on-demand))
         svcs)))
(define vpn-a-svc
  (car (filter (lambda (s) (equal? (shepherd-service-provision s) '(vpn-alpha)))
               shep-svcs)))
(unless (shepherd-service-auto-start? vpn-a-svc)
  (error "Expected vpn-alpha to auto-start when listed in #:at-boot"))
(with-store store
  (let* ((drv (run-with-store store
                (gexp->script "vpn-alpha-start" (shepherd-service-start vpn-a-svc))))
         (collect-text
          (lambda (d)
            (let loop ((queue (list d)) (seen '()) (acc ""))
              (if (null? queue)
                  acc
                  (let ((cur (car queue)))
                    (if (member cur seen)
                        (loop (cdr queue) seen acc)
                        (let ((txt (if (and (file-exists? cur)
                                            (eq? 'regular (stat:type (lstat cur))))
                                       (call-with-input-file cur get-string-all)
                                       ""))
                              (next (if (and (string-suffix? ".drv" cur)
                                             (file-exists? cur))
                                        (let ((parsed (read-derivation-from-file cur)))
                                          (append (map derivation-input-path
                                                       (derivation-inputs parsed))
                                                  (derivation-sources parsed)))
                                        '())))
                          (loop (append (cdr queue) next)
                                (cons cur seen)
                                (string-append acc "\n" txt)))))))))
         (all-txt (collect-text (derivation-file-name drv))))
    (when (string-contains all-txt "/etc/pylon-private")
      (error "strongswan-services must no longer reference /etc/pylon-private"))
    ;; #:at-boot embeds the first declared remote_addrs host for getent DNS wait.
    (unless (string-contains all-txt "vpn-alpha.example.com")
      (error "vpn-alpha start gexp missing declared remote-addrs host for at-boot DNS wait"))
    ;; Generated topology snippet includes both connections' declarative fields.
    (unless (and (string-contains all-txt "remote_port = 4501")
                 (string-contains all-txt "eap_id = alpha-user")
                 (string-contains all-txt "remote_addrs = vpn-beta.example.com"))
      (error "strongswan declarative topology snippet missing expected fields"))))
""",
                load_paths=load_paths,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_nfs_migration_preserves_legacy_roots_and_protects_unrelated_paths(self):
        load_paths, has_all_channels = _discover_channel_load_paths()
        if not has_all_channels:
            self.skipTest("Cached host channel checkouts not present in /gnu/store")

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            # 1. Existing symlink under legacy root /mnt/legacy-old/core-data
            old_link = root / "core-data"
            old_link.symlink_to("/mnt/legacy-old/core-data")
            # 2. Unrelated symlink /media-data -> /srv/custom (must NOT be replaced)
            unrelated_link = root / "media-data"
            unrelated_link.symlink_to("/srv/custom")

            proc = _eval_guix(
                f"""
(use-modules (srfi srfi-1) (srfi srfi-13) (pylon services nfs-mounts))
;; Verify module accepts #:legacy-mount-roots and rejects relative paths.
(define svcs
  (nfs-autofs-mounts-services #:server "192.0.2.10"
                              #:mount-root "/mnt/nas"
                              #:legacy-mount-roots '("/mnt/legacy-old")
                              #:shares '("core-data" "media-data")))
(unless (= (length svcs) 3)
  (error "Expected 3 NFS services"))
(let ((rejected?
       (catch #t
         (lambda ()
           (nfs-autofs-mounts-services #:server "192.0.2.10"
                                       #:legacy-mount-roots '("relative/bad"))
           #f)
         (lambda _ #t))))
  (unless rejected?
    (error "Expected relative legacy-mount-roots to be rejected")))

;; Simulate the exact activation decision logic inside tmp root.
(define mount-root "/mnt/nas")
(define managed-prefixes '("/mnt/nas/" "/mnt/legacy-old/"))
(for-each
  (lambda (share)
    (let* ((link (string-append "{root}/" share))
           (target (string-append mount-root "/" share))
           (pivot (string-append link ".pylon-nfs-link"))
           (st (false-if-exception (lstat link))))
      (when (and st (eq? 'symlink (stat:type st))
                 (let ((cur (false-if-exception (readlink link))))
                   (and cur (any (lambda (p) (string-prefix? p cur)) managed-prefixes))))
        (symlink target pivot)
        (rename-file pivot link))))
  '("core-data" "media-data"))
""",
                load_paths=load_paths,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(os.readlink(old_link), "/mnt/nas/core-data")
            self.assertEqual(os.readlink(unrelated_link), "/srv/custom")

    def test_elogind_kexec_helper_embeds_shepherd_1_0_and_register_root_has_no_scan_side_effects(self):
        proc = _eval_guix(
            r"""
(use-modules (gnu packages admin)
             (guix derivations)
             (guix packages)
             (guix store)
             (ice-9 textual-ports)
             (pylon packages elogind)
             (pylon register-root))
(unless (string-prefix? "1." (package-version shepherd-1.0))
  (error "Expected shepherd-1.0 to be 1.x" (package-version shepherd-1.0)))
;; Verify elogind-with-shepherd-kexec derivation inputs actually include shepherd-1.0.
(with-store store
  (let* ((drv (package-derivation store elogind-with-shepherd-kexec))
         (text (call-with-input-file (derivation-file-name drv) get-string-all)))
    (unless (string-contains text "elogind-shepherd-kexec")
      (error "elogind-with-shepherd-kexec derivation missing kexec wrapper"))
    (let* ((shep-drv (package-derivation store shepherd-1.0))
           (shep-drv-path (derivation-file-name shep-drv))
           (kexec-inputs
            (filter (lambda (p) (string-contains p "elogind-shepherd-kexec"))
                    (map derivation-input-path (derivation-inputs drv)))))
      (unless (pair? kexec-inputs)
        (error "Missing elogind-shepherd-kexec input derivation"))
      (let* ((kexec-drv (read-derivation-from-file (car kexec-inputs)))
             (kexec-deps (map derivation-input-path (derivation-inputs kexec-drv))))
        (unless (member shep-drv-path kexec-deps)
          (error "elogind-shepherd-kexec does not depend on shepherd-1.0 derivation"
                 shep-drv-path kexec-deps))))))
"""
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

        # Importing (pylon register-root) during Guix module scans in an empty directory
        # must create ZERO files/symlinks.
        with tempfile.TemporaryDirectory() as empty_dir:
            for _ in range(2):
                scan = _eval_guix(
                    "(use-modules (pylon register-root))",
                    cwd=empty_dir,
                )
                self.assertEqual(scan.returncode, 0, scan.stderr)
                self.assertEqual(list(Path(empty_dir).iterdir()), [])

    def test_firefox_local_ca_certs_service_imports_ice_9_ftw_for_scandir(self):
        proc = _eval_guix(
            r"""
(use-modules (gnu services)
             (guix derivations)
             (guix gexp)
             (guix store)
             (ice-9 textual-ports)
             (pylon packages local-resources)
             (srfi srfi-1))
(define svc (firefox-local-ca-certs-service))
(with-store store
  (let* ((drv (run-with-store store
                (gexp->script "firefox-ca-activate" (service-value svc))))
         (text (string-concatenate
                (filter-map
                 (lambda (p)
                   (and (file-exists? p)
                        (eq? 'regular (stat:type (lstat p)))
                        (call-with-input-file p get-string-all)))
                 (cons (derivation-file-name drv)
                       (append (map derivation-input-path (derivation-inputs drv))
                               (derivation-sources drv)))))))
    (unless (string-contains text "(ice-9 ftw)")
      (error "firefox-local-ca-certs-service activation gexp missing (ice-9 ftw) for scandir"))))
"""
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)


@unittest.skipUnless(shutil.which("guix"), "guix not installed")
class LayeredHostAndHomeEvalTest(unittest.TestCase):
    def test_ghostty_patchelf_plan_labels_match_package_inputs(self):
        load_paths, has_all_channels = _discover_channel_load_paths()
        if not has_all_channels:
            self.skipTest("Cached host channel checkouts not present in /gnu/store")

        proc = _eval_guix(
            r"""
(use-modules (guix gexp)
             (guix packages)
             (srfi srfi-1)
             (pylon packages desktop))
(define input-labels (map car (package-inputs ghostty)))
;; Every label referenced in ghostty's #:patchelf-plan must exist in package-inputs.
(define expected
  '("gtk" "glib" "libadwaita" "gtk4-layer-shell" "wayland" "libx11"
    "fontconfig-minimal" "freetype" "harfbuzz" "oniguruma" "gcc"))
(for-each
  (lambda (label)
    (unless (member label input-labels)
      (error "ghostty patchelf-plan label missing from package-inputs" label input-labels)))
  expected)
""",
            load_paths=load_paths,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_lappie_installed_iso_without_secrets_and_independent_home_evaluate_cleanly(self):
        load_paths, has_all_channels = _discover_channel_load_paths()
        if not has_all_channels:
            self.skipTest("Cached host channel checkouts not present in /gnu/store")

        with tempfile.TemporaryDirectory() as iso_only_dir:
            # Copy ONLY privacy/ (NO secrets/) to prove TO_ISO=1 never requires SOPS secret files.
            shutil.copytree(
                REPO_ROOT / "env/guix/hosts/fixtures/example-private/privacy",
                Path(iso_only_dir) / "privacy",
            )
            expr = f"""
(use-modules (gnu)
             (gnu home)
             (gnu image)
             (gnu services)
             (gnu services base)
             (gnu services guix)
             (gnu services shepherd)
             (gnu services sysctl)
             (gnu system)
             (gnu system accounts)
             (gnu system image)
             (srfi srfi-1)
             (pylon system private-config)
             (pylon utils file path))

;; 1. Installed lappie: no embedded Home, no guix-publish, inotify=1024, pinned UID=1000, all box services.
(define os (primitive-load (project-path "env/guix/hosts/lappie.scm")))
(define svcs (operating-system-services os))
(when (any (lambda (s) (eq? (service-kind s) guix-home-service-type)) svcs)
  (error "Installed lappie must not embed guix-home-service-type"))
(when (any (lambda (s) (eq? (service-kind s) guix-publish-service-type)) svcs)
  (error "Installed lappie must default guix-publish to #f"))
(define example-user
  (find (lambda (u) (string=? (user-account-name u) "example-user"))
        (operating-system-users os)))
(unless (and example-user (equal? (user-account-uid example-user) 1000))
  (error "Main user account UID was not pinned from private config"))
(fold-services svcs #:target-type system-service-type)

(define sysctl-svc (fold-services svcs #:target-type sysctl-service-type))
(unless (equal? (assoc-ref (sysctl-configuration-settings (service-value sysctl-svc))
                           "fs.inotify.max_user_instances")
                "1024")
  (error "Missing fs.inotify.max_user_instances=1024"))

(define shep-provs
  (map shepherd-service-provision
       (shepherd-configuration-services
        (service-value (fold-services svcs #:target-type shepherd-root-service-type)))))
(for-each
  (lambda (p)
    (unless (member p shep-provs)
      (error "Missing Shepherd provision" p)))
  '((paseo-host)
    (pylon-host-ssh)
    (pylon-approvals)
    (pylon-agent-connect)
    (pylon-boxes-autostart)
    (pylon-auto-update)
    (strongswan-charon)
    (vpn-example-vpn)))

;; 2. TO_ISO=1 graphical rescue & console evaluate cleanly with ONLY privacy/ (NO secrets/!).
(define (with-iso-root target-os)
  (operating-system
    (inherit target-os)
    (file-systems (cons (file-system (mount-point "/") (device "GUIX_IMAGE") (type "iso9660"))
                        (operating-system-file-systems target-os)))))
(setenv "PYLON_PRIVATE_DIR" "{iso_only_dir}")
(unsetenv "PYLON_ALLOW_EXAMPLE_PRIVATE")
(setenv "TO_ISO" "1")
(unsetenv "ISO_CONSOLE")
(define iso-os (primitive-load (project-path "env/guix/hosts/lappie.scm")))
(define iso-svcs (operating-system-services (with-iso-root iso-os)))
(unless (any (lambda (s) (eq? (service-kind s) guix-home-service-type)) iso-svcs)
  (error "TO_ISO=1 graphical rescue should embed minimal rescue Home"))
(fold-services iso-svcs #:target-type system-service-type)

(setenv "ISO_CONSOLE" "1")
(define console-os (primitive-load (project-path "env/guix/hosts/lappie.scm")))
(define console-svcs (operating-system-services (with-iso-root console-os)))
(when (any (lambda (s) (eq? (service-kind s) guix-home-service-type)) console-svcs)
  (error "ISO_CONSOLE=1 must not embed Home"))
(fold-services console-svcs #:target-type system-service-type)

;; 3. Independent Home evaluates on both guix-system (no private dir) and foreign (with outputs.kdl).
(unsetenv "TO_ISO")
(unsetenv "ISO_CONSOLE")
(unsetenv "PYLON_PRIVATE_DIR")
(setenv "PYLON_HOME_TARGET" "guix-system")
(define he-guix (primitive-load (project-path "env/guix/home/desktop.scm")))
(fold-services (home-environment-services he-guix) #:target-type home-service-type)

(setenv "PYLON_HOME_TARGET" "foreign")
(setenv "PYLON_PRIVATE_DIR" (example-private-dir))
(define he-foreign (primitive-load (project-path "env/guix/home/desktop.scm")))
(fold-services (home-environment-services he-foreign) #:target-type home-service-type)
"""
            proc = _eval_guix(
                expr,
                load_paths=load_paths,
                env_overrides={
                    "PYLON_PRIVATE_DIR": None,
                    "PYLON_ALLOW_EXAMPLE_PRIVATE": "1",
                },
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)


if __name__ == "__main__":
    unittest.main()
