"""Unit tests for skills/agent-collaboration/scripts/delegate.py."""

from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

_MODULE_PATH = (
    Path(__file__).resolve().parents[3]
    / "skills"
    / "agent-collaboration"
    / "scripts"
    / "delegate.py"
)
_SPEC = importlib.util.spec_from_file_location("agent_collab_delegate", _MODULE_PATH)
assert _SPEC is not None and _SPEC.loader is not None
delegate = importlib.util.module_from_spec(_SPEC)
sys.modules[_SPEC.name] = delegate
_SPEC.loader.exec_module(delegate)


class DelegateWrapperTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="agent-collab-test-"))
        self.enterContext(mock.patch.dict(os.environ, {"XDG_CONFIG_HOME": str(self.tmp)}))

    def tearDown(self):
        shutil.rmtree(self.tmp, ignore_errors=True)

    def test_alias_and_local_config_layering(self):
        cfg_file = self.tmp / "models.toml"
        cfg_file.write_text(
            '[aliases]\n'
            'gpt = "gpt-6.2-sol"\n'
            '\n'
            '[models."gemini-4-neon"]\n'
            'harness = "opencode"\n'
            'model = "google/gemini-4-neon"\n'
            'effort = "high"\n',
            encoding="utf-8",
        )
        cfg = delegate.load_config(cfg_file)

        # Sandboxed codex defaults to full-access for exec tasks and auto for review/search tasks.
        t_gpt = delegate.resolve_target(cfg, kind="exec", model_query="GPT")
        self.assertEqual(t_gpt.logical_model, "gpt-6.2-sol")
        self.assertEqual(t_gpt.harness, "codex")
        self.assertEqual(t_gpt.effort, "xhigh")
        self.assertEqual(t_gpt.mode, "full-access")

        t_gpt_rev = delegate.resolve_target(cfg, kind="review", model_query="GPT")
        self.assertEqual(t_gpt_rev.mode, "auto")

        # Per-host harness + backend model ID override for gemini-4-neon -> opencode
        t_gem_rev = delegate.resolve_target(cfg, kind="review", model_query="Neon")
        self.assertEqual(t_gem_rev.logical_model, "gemini-4-neon")
        self.assertEqual(t_gem_rev.harness, "opencode")
        self.assertEqual(t_gem_rev.provider_model_id, "google/gemini-4-neon")
        self.assertEqual(t_gem_rev.mode, "plan")
        self.assertEqual(t_gem_rev.effort, "high")

        t_gem_exec = delegate.resolve_target(cfg, kind="exec", model_query="gemini", effort="xhigh")
        self.assertEqual(t_gem_exec.mode, "build")
        self.assertEqual(t_gem_exec.effort, "xhigh")

        t_claude = delegate.resolve_target(cfg, kind="review", model_query="opus")
        self.assertEqual(t_claude.logical_model, "claude-opus-5-5")
        self.assertEqual(t_claude.harness, "claude")
        self.assertEqual(t_claude.mode, "plan")
        self.assertEqual(t_claude.effort, "high")

    def test_per_host_defaults_and_explicit_family_override(self):
        scalar_cfg_file = self.tmp / "scalar_models.toml"
        scalar_cfg_file.write_text('[defaults]\nexec = "sol"\n', encoding="utf-8")
        scalar_cfg = delegate.load_config(scalar_cfg_file)
        self.assertEqual(
            [c.logical_model for c in delegate.order_default_candidates(scalar_cfg, kind="exec")],
            ["gpt-6.2-sol"],
        )

        cfg_file = self.tmp / "models.toml"
        cfg_file.write_text(
            '[defaults]\n'
            'exec = ["gpt-6.2-sol", "neon"]\n'
            'search = ["gpt-6.3-astra", "opus"]\n'
            'review = ["gpt-6.3-astra", "opus", "neon"]\n',
            encoding="utf-8",
        )
        cfg = delegate.load_config(cfg_file)

        exec_cands = delegate.order_default_candidates(cfg, kind="exec")
        self.assertEqual([c.logical_model for c in exec_cands], ["gpt-6.2-sol", "gemini-4-neon"])

        # Even when the caller uses the first model's family and heterogeneous fallbacks exist,
        # default selection follows configured order without probing the caller agent across all kinds.
        for kind, expected in (
            ("exec", "gpt-6.2-sol"),
            ("search", "gpt-6.3-astra"),
            ("review", "gpt-6.3-astra"),
        ):
            with (
                mock.patch.dict(os.environ, {"PASEO_AGENT_ID": "main"}),
                mock.patch.object(
                    delegate, "_inspect_agent", side_effect=AssertionError("should not inspect caller")
                ),
                mock.patch.object(delegate, "preflight_target", return_value={}),
            ):
                selected, _, skipped = delegate.select_target(
                    cfg,
                    kind=kind,
                    model_query=None,
                    effort=None,
                    harness=None,
                    provider_model_id=None,
                    mode=None,
                    avoid_family=None,
                    host=None,
                    allow_host_provider=False,
                    no_preflight=False,
                )
            self.assertEqual(selected.logical_model, expected)
            self.assertEqual(skipped, [])

        # Explicit avoid_family moves matching models to the end while keeping them as fallbacks.
        rev_cands = delegate.order_default_candidates(cfg, kind="review", avoid_family="gpt")
        self.assertEqual(
            [c.logical_model for c in rev_cands],
            ["claude-opus-5-5", "gemini-4-neon", "gpt-6.3-astra"],
        )

        # Preflight skips unavailable candidates and falls back to first working one.
        def fake_preflight(target, *, host, allow_host_provider):
            if target.logical_model != "gpt-6.3-astra":
                raise delegate.DelegateError(f"{target.harness} unavailable")
            return {"provider_label": "sandbox", "is_host_provider": False, "supported_thinking": ["xhigh"]}

        with mock.patch.object(delegate, "preflight_target", side_effect=fake_preflight):
            selected, _, skipped = delegate.select_target(
                cfg,
                kind="review",
                model_query=None,
                effort=None,
                harness=None,
                provider_model_id=None,
                mode=None,
                avoid_family="openai",
                host=None,
                allow_host_provider=False,
                no_preflight=False,
            )
        self.assertEqual(selected.logical_model, "gpt-6.3-astra")
        self.assertEqual([s["model"] for s in skipped], ["claude-opus-5-5", "gemini-4-neon"])

    def test_harness_override_requires_matching_provider_model_id(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        with self.assertRaises(delegate.DelegateError) as ctx:
            delegate.resolve_target(cfg, kind="review", model_query="astra", harness="opencode")
        self.assertIn("provider-model-id", str(ctx.exception))

        resolved = delegate.resolve_target(
            cfg,
            kind="review",
            model_query="astra",
            harness="opencode",
            provider_model_id="openai/gpt-6.3-astra",
        )
        self.assertEqual(resolved.harness, "opencode")
        self.assertEqual(resolved.provider_model_id, "openai/gpt-6.3-astra")
        self.assertEqual(resolved.mode, "plan")
        self.assertEqual(resolved.effort, "xhigh")

    def test_unknown_model_fails_without_guessing(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        with self.assertRaises(delegate.DelegateError) as ctx:
            delegate.resolve_target(cfg, kind="review", model_query="nonexistent-model")
        self.assertIn("unknown model or alias", str(ctx.exception))

    def test_box_socket_host_auto_detection(self):
        fake_sock = self.tmp / "paseo.sock"
        with mock.patch.dict("os.environ", {}, clear=True):
            self.assertIsNone(delegate.detect_paseo_host(None, box_socket=fake_sock))
            fake_sock.write_text("", encoding="utf-8")
            self.assertEqual(
                delegate.detect_paseo_host(None, box_socket=fake_sock),
                f"unix://{fake_sock}",
            )
            self.assertEqual(
                delegate.detect_paseo_host("unix:///custom.sock", box_socket=fake_sock),
                "unix:///custom.sock",
            )

    def test_workspace_snapshot_catches_reedit_of_already_modified_file(self):
        repo = self.tmp / "repo"
        repo.mkdir()
        subprocess.run(["git", "-C", str(repo), "init", "-q"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.email", "t@example.com"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.name", "Test"], check=True)
        tracked = repo / "app.py"
        tracked.write_text("v1\n", encoding="utf-8")
        subprocess.run(["git", "-C", str(repo), "add", "app.py"], check=True)
        subprocess.run(["git", "-C", str(repo), "commit", "-q", "-m", "init"], check=True)

        tracked.write_text("v2\n", encoding="utf-8")
        before = delegate.snapshot_workspace(repo)
        self.assertTrue(delegate.compare_snapshots(before, delegate.snapshot_workspace(repo))["unchanged"])

        tracked.write_text("v3-tampered\n", encoding="utf-8")
        after = delegate.snapshot_workspace(repo)
        diff = delegate.compare_snapshots(before, after)
        self.assertFalse(diff["unchanged"])
        self.assertTrue(diff["diff_changed"])
        self.assertEqual(diff["changed_paths"], ["app.py"])

    def test_extract_turn_reply_uses_current_turn_boundary(self):
        logs = {
            "items": [
                {"type": "assistant_message", "text": "turn 1 progress"},
                {"type": "assistant_message", "text": "turn 1 final"},
                {"type": "user_message", "text": "follow up"},
                {"type": "tool_call", "name": "shell"},
                {"type": "assistant_message", "text": "turn 2 progress"},
                {"type": "assistant_message", "text": "turn 2 final"},
            ]
        }
        r = delegate.extract_turn_reply(logs, after_index=0)
        self.assertEqual(r["final_reply"], "turn 2 final")
        self.assertEqual(r["assistant_messages"], ["turn 2 progress", "turn 2 final"])

        r_slice = delegate.extract_turn_reply(logs, after_index=2)
        self.assertEqual(r_slice["final_reply"], "turn 2 final")

    def test_send_kind_labels(self):
        for kind in ("exec", "search", "review", "write"):
            with (
                self.subTest(kind=kind),
                mock.patch.object(delegate, "_inspect_agent", return_value={"Id": "ag", "Cwd": str(self.tmp)}),
                mock.patch.object(delegate, "_ls_agents", return_value=[{"id": "ag", "labels": {"kind": kind}}]),
                mock.patch.object(delegate, "snapshot_workspace", return_value={"cwd": str(self.tmp)}) as snapshot,
                mock.patch.object(delegate, "_logs_agent", return_value={"items": []}),
                mock.patch.object(delegate.subprocess, "run", return_value=subprocess.CompletedProcess([], 0, "{}", "")) as run,
                contextlib.redirect_stdout(io.StringIO()),
                contextlib.redirect_stderr(io.StringIO()) as err,
            ):
                rc = delegate.main(["send", "ag", "--task", "follow up", "--no-wait"])
                if kind in ("exec", "search"):
                    self.assertEqual(rc, 0, err.getvalue())
                    run.assert_called_once()
                    self.assertIn("send", run.call_args.args[0])
                    self.assertEqual(snapshot.called, kind == "search")
                else:
                    self.assertEqual(rc, 1)
                    self.assertIn("review agent" if kind == "review" else "unsupported kind label", err.getvalue())
                    run.assert_not_called()

    def test_build_run_command_rejects_round_above_three(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        target = delegate.resolve_target(cfg, kind="review", model_query="astra")
        cmd_r3 = delegate.build_run_command(
            target,
            host=None,
            title="R3",
            task="check",
            workspace_id="wks_1",
            round_num=3,
        )
        self.assertIn("round=3", cmd_r3)
        with self.assertRaises(delegate.DelegateError):
            delegate.build_run_command(
                target,
                host=None,
                title="R4",
                task="check",
                workspace_id="wks_1",
                round_num=4,
            )

    def test_mode_omitted_for_modeless_harness_like_pi(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        target = delegate.resolve_target(
            cfg,
            kind="review",
            model_query="opus",
            harness="pi",
            provider_model_id="upstream/claude-opus-5-5",
        )
        self.assertEqual(target.mode, "")
        self.assertEqual(target.read_guarantee, "soft")
        cmd = delegate.build_run_command(
            target,
            host=None,
            title="R1",
            task="review",
            workspace_id="wks_1",
            round_num=1,
        )
        self.assertNotIn("--mode", cmd)
        self.assertIn("pi", cmd)

    def test_mcp_create_agent_preview_and_snapshot_cli(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        t_exec = delegate.resolve_target(cfg, kind="exec", model_query="astra")
        mcp_exec = delegate.build_mcp_create_agent_args(t_exec, workspace_id="wks_abc")
        self.assertEqual(mcp_exec["provider"], "codex/gpt-6.3-astra")
        self.assertEqual(mcp_exec["settings"], {"modeId": "full-access", "thinkingOptionId": "xhigh"})
        self.assertEqual(mcp_exec["labels"], {"kind": "exec"})
        self.assertEqual(mcp_exec["workspaceId"], "wks_abc")
        self.assertNotIn("background", mcp_exec)
        self.assertTrue(mcp_exec["notifyOnFinish"])

        mcp_bg = delegate.build_mcp_create_agent_args(t_exec, background=True)
        self.assertTrue(mcp_bg["background"])

        t_pi = delegate.resolve_target(
            cfg,
            kind="review",
            model_query="opus",
            harness="pi",
            provider_model_id="home-claude/claude-opus-5-5",
        )
        mcp_pi = delegate.build_mcp_create_agent_args(t_pi, round_num=2)
        self.assertEqual(mcp_pi["provider"], "pi/home-claude/claude-opus-5-5")
        self.assertEqual(mcp_pi["settings"], {"thinkingOptionId": "high"})
        self.assertEqual(mcp_pi["labels"], {"kind": "review", "round": "2"})

        mcp_pi_r3 = delegate.build_mcp_create_agent_args(t_pi, round_num=3)
        self.assertEqual(mcp_pi_r3["labels"], {"kind": "review", "round": "3"})

        with self.assertRaises(delegate.DelegateError):
            delegate.build_mcp_create_agent_args(t_pi, round_num=4)
        with self.assertRaises(delegate.DelegateError):
            delegate.build_mcp_create_agent_args(t_pi, title="x" * 61)
        # 31 surrogate-pair emoji = 62 UTF-16 code units -> rejected to match Paseo JS validation.
        with self.assertRaises(delegate.DelegateError):
            delegate.build_mcp_create_agent_args(t_pi, title="\U0001f680" * 31)

        repo = self.tmp / "snap_repo"
        repo.mkdir()
        subprocess.run(["git", "-C", str(repo), "init", "-q"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.email", "t@example.com"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.name", "Test"], check=True)
        f = repo / "demo.txt"
        f.write_text("one\n", encoding="utf-8")
        subprocess.run(["git", "-C", str(repo), "add", "demo.txt"], check=True)
        subprocess.run(["git", "-C", str(repo), "commit", "-q", "-m", "init"], check=True)

        snap_file = self.tmp / "before.json"
        with contextlib.redirect_stdout(io.StringIO()):
            self.assertEqual(delegate.main(["snapshot", str(repo), "--out", str(snap_file)]), 0)
            self.assertEqual(delegate.main(["snapshot", str(repo), "--compare", str(snap_file)]), 0)
            f.write_text("tampered\n", encoding="utf-8")
            self.assertEqual(delegate.main(["snapshot", str(repo), "--compare", str(snap_file)]), 3)

    def test_review_mode_override_and_custom_harness_downgrade_read_guarantee(self):
        cfg_file = self.tmp / "custom.toml"
        cfg_file.write_text(
            '[models."custom-model"]\n'
            'harness = "custom"\n'
            'model = "m1"\n'
            'effort = "high"\n'
            '[harnesses.custom]\n'
            'read_mode = "ro"\n'
            'write_mode = "rw"\n',
            encoding="utf-8",
        )
        cfg = delegate.load_config(cfg_file)

        # Default claude review uses plan -> read_guarantee == "plan".
        t_plan = delegate.resolve_target(cfg, kind="review", model_query="opus")
        self.assertEqual(t_plan.read_guarantee, "plan")

        # Overriding review mode to editable downgrades read_guarantee to "soft".
        t_edit = delegate.resolve_target(cfg, kind="review", model_query="opus", mode="acceptEdits")
        self.assertEqual(t_edit.mode, "acceptEdits")
        self.assertEqual(t_edit.read_guarantee, "soft")

        # Custom harness without explicit plan guarantee defaults to "soft", never "unknown".
        t_custom = delegate.resolve_target(cfg, kind="review", model_query="custom-model")
        self.assertEqual(t_custom.read_guarantee, "soft")

    def test_no_preflight_still_blocks_host_providers(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        with self.assertRaises(delegate.DelegateError) as ctx:
            delegate.select_target(
                cfg,
                kind="review",
                model_query="astra",
                effort=None,
                harness="codex-host",
                provider_model_id="gpt-6.3-astra",
                mode="auto",
                avoid_family=None,
                host=None,
                allow_host_provider=False,
                no_preflight=True,
            )
        self.assertIn("host-privileged", str(ctx.exception))

    def test_snapshot_validation_cross_workspace_and_collect_before_snapshot(self):
        repo_a = self.tmp / "repo_a"
        repo_b = self.tmp / "repo_b"
        for repo in (repo_a, repo_b):
            repo.mkdir()
            subprocess.run(["git", "-C", str(repo), "init", "-q"], check=True)
            subprocess.run(["git", "-C", str(repo), "config", "user.email", "t@example.com"], check=True)
            subprocess.run(["git", "-C", str(repo), "config", "user.name", "Test"], check=True)
            (repo / "a.txt").write_text("same\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(repo), "add", "a.txt"], check=True)
            subprocess.run(["git", "-C", str(repo), "commit", "-q", "-m", "init"], check=True)

        snap_a = delegate.snapshot_workspace(repo_a)
        snap_b = delegate.snapshot_workspace(repo_b)
        with self.assertRaises(delegate.DelegateError) as ctx:
            delegate.compare_snapshots(snap_a, snap_b)
        self.assertIn("cwd mismatch", str(ctx.exception))

        # Malformed snapshots raise clean DelegateError instead of KeyError/TypeError.
        for bad in ({}, {**snap_a, "file_hashes": ["not-a-dict"]}):
            with self.assertRaises(delegate.DelegateError):
                delegate.compare_snapshots(bad, snap_a)

        # CLI collect --before-snapshot catches edits and exits 3.
        snap_file = self.tmp / "repo_a_before.json"
        with contextlib.redirect_stdout(io.StringIO()):
            self.assertEqual(delegate.main(["snapshot", str(repo_a), "--out", str(snap_file)]), 0)
        (repo_a / "a.txt").write_text("modified\n", encoding="utf-8")

        fake_inspect = {
            "Id": "ag-1",
            "Status": "idle",
            "Cwd": str(repo_a.resolve()),
            "PendingPermissions": [],
        }
        fake_logs = {"items": [{"type": "assistant_message", "text": "done"}]}
        fake_ls_review = [{"id": "ag-1", "workspaceId": "wks_1", "labels": {"kind": "review"}}]
        with (
            mock.patch.object(delegate, "_inspect_agent", return_value=fake_inspect),
            mock.patch.object(delegate, "_ls_agents", return_value=fake_ls_review),
            mock.patch.object(delegate, "_logs_agent", return_value=fake_logs),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            rc = delegate.main(["collect", "ag-1", "--before-snapshot", str(snap_file)])
        self.assertEqual(rc, 3)

        # Missing Cwd or deleted target worktree with --before-snapshot must fail (exit 3), not pass.
        fake_no_cwd = {"Id": "ag-1", "Status": "idle", "PendingPermissions": []}
        with (
            mock.patch.object(delegate, "_inspect_agent", return_value=fake_no_cwd),
            mock.patch.object(delegate, "_ls_agents", return_value=fake_ls_review),
            mock.patch.object(delegate, "_logs_agent", return_value=fake_logs),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            self.assertEqual(delegate.main(["collect", "ag-1", "--before-snapshot", str(snap_file)]), 3)

        shutil.rmtree(repo_a)
        with (
            mock.patch.object(delegate, "_inspect_agent", return_value=fake_inspect),
            mock.patch.object(delegate, "_ls_agents", return_value=fake_ls_review),
            mock.patch.object(delegate, "_logs_agent", return_value=fake_logs),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            self.assertEqual(delegate.main(["collect", "ag-1", "--before-snapshot", str(snap_file)]), 3)

    def test_snapshot_in_subdirectory_hashes_untracked_files_and_run_forbids_no_preflight(self):
        repo = self.tmp / "sub_repo"
        sub = repo / "nested"
        sub.mkdir(parents=True)
        subprocess.run(["git", "-C", str(repo), "init", "-q"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.email", "t@example.com"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.name", "Test"], check=True)
        (repo / "README.md").write_text("hi\n", encoding="utf-8")
        subprocess.run(["git", "-C", str(repo), "add", "README.md"], check=True)
        subprocess.run(["git", "-C", str(repo), "commit", "-q", "-m", "init"], check=True)

        untracked = sub / "note.txt"
        untracked.write_text("v1\n", encoding="utf-8")
        before = delegate.snapshot_workspace(sub)
        self.assertEqual(before["cwd"], str(sub.resolve()))
        self.assertTrue(before["file_hashes"]["nested/note.txt"].startswith("file:"))

        untracked.write_text("v2\n", encoding="utf-8")
        diff = delegate.compare_snapshots(before, delegate.snapshot_workspace(sub))
        self.assertFalse(diff["unchanged"])
        self.assertEqual(diff["changed_paths"], ["nested/note.txt"])

        # `run` must not accept `--no-preflight` (prevents bypassing label-based host provider guard).
        with contextlib.redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit):
                delegate.build_parser().parse_args(["run", "--kind", "review", "--no-preflight"])

    def test_search_kind_labels_followup_and_opencode_soft_read_guarantee(self):
        cfg_file = self.tmp / "models.toml"
        cfg_file.write_text(
            '[defaults]\nreview = ["sol", "neon"]\n'
            '[models."gemini-4-neon"]\nharness = "opencode"\nmodel = "google/gemini-4-neon"\neffort = "high"\n',
            encoding="utf-8",
        )
        cfg = delegate.load_config(cfg_file)
        # When models.toml defines a non-default [defaults].review, search inherits that exact order.
        self.assertEqual(cfg["defaults"]["search"], ["sol", "neon"])

        # Explicit [defaults].search overrides [defaults].review.
        cfg_override = self.tmp / "models-search-override.toml"
        cfg_override.write_text(
            '[defaults]\nreview = ["sol", "neon"]\nsearch = ["neon"]\n',
            encoding="utf-8",
        )
        self.assertEqual(delegate.load_config(cfg_override)["defaults"]["search"], ["neon"])

        # OpenCode plan mode is soft-read-only (not hard plan guarantee).
        t_oc = delegate.resolve_target(cfg, kind="search", model_query="gemini")
        self.assertEqual(t_oc.mode, "plan")
        self.assertEqual(t_oc.read_guarantee, "soft")

        # Search MCP preview omits round label and uses search title; rejects --round.
        mcp = delegate.build_mcp_create_agent_args(t_oc, workspace_id="wks_1")
        self.assertEqual(mcp["labels"], {"kind": "search"})
        self.assertEqual(mcp["title"], "search: gemini-4-neon")
        with self.assertRaises(delegate.DelegateError):
            delegate.build_mcp_create_agent_args(t_oc, round_num=1)

        # CLI send allows kind=search and verifies target worktree snapshot stays unchanged.
        repo = self.tmp / "search_repo"
        repo.mkdir()
        subprocess.run(["git", "-C", str(repo), "init", "-q"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.email", "t@example.com"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.name", "Test"], check=True)
        (repo / "f.txt").write_text("orig\n", encoding="utf-8")
        subprocess.run(["git", "-C", str(repo), "add", "f.txt"], check=True)
        subprocess.run(["git", "-C", str(repo), "commit", "-q", "-m", "init"], check=True)

        fake_inspect = {
            "Id": "ag-s",
            "Status": "idle",
            "Cwd": str(repo.resolve()),
            "PendingPermissions": [],
        }
        fake_logs_before = {"items": [{"type": "assistant_message", "text": "first"}]}
        fake_logs_after = {
            "items": [
                {"type": "assistant_message", "text": "first"},
                {"type": "assistant_message", "text": "second"},
            ]
        }

        real_run = subprocess.run

        def fake_run_edit(cmd, *args, **kwargs):
            if cmd and cmd[0] == "paseo":
                (repo / "f.txt").write_text("mutated\n", encoding="utf-8")
                return mock.Mock(returncode=0, stdout='{"status": "idle"}', stderr="")
            return real_run(cmd, *args, **kwargs)

        with (
            mock.patch.object(
                delegate, "_ls_agents", return_value=[{"id": "ag-s", "workspaceId": "wks_1", "labels": {"kind": "search"}}]
            ),
            mock.patch.object(delegate, "_inspect_agent", return_value=fake_inspect),
            mock.patch.object(delegate, "_logs_agent", side_effect=[fake_logs_before, fake_logs_after]),
            mock.patch.object(delegate.subprocess, "run", side_effect=fake_run_edit),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            rc = delegate.main(["send", "ag-s", "--task", "follow up"])
        self.assertEqual(rc, 3)

    def test_search_fallback_without_review_and_cli_collect_send_guards(self):
        # When models.toml omits both review and search, search still inherits review's built-in order.
        cfg_file = self.tmp / "only-exec.toml"
        cfg_file.write_text('[defaults]\nexec = ["gpt-6.3-astra"]\n', encoding="utf-8")
        cfg = delegate.load_config(cfg_file)
        self.assertEqual(cfg["defaults"]["search"], cfg["defaults"]["review"])
        self.assertEqual(cfg["defaults"]["search"], ["claude-opus-5-5", "gpt-6.3-astra"])

        # send refuses agents missing from paseo ls or lacking an exec/search kind label.
        with (
            mock.patch.object(delegate, "_inspect_agent", return_value={"Id": "ag-nolabel"}),
            mock.patch.object(delegate, "_ls_agents", return_value=[{"id": "ag-nolabel", "workspaceId": "wks_1"}]),
            contextlib.redirect_stderr(io.StringIO()),
        ):
            self.assertEqual(delegate.main(["send", "ag-nolabel", "--task", "hi"]), 1)

        with (
            mock.patch.object(delegate, "_inspect_agent", return_value={"Id": "ag-missing"}),
            mock.patch.object(delegate, "_ls_agents", return_value=[]),
            contextlib.redirect_stderr(io.StringIO()),
        ):
            self.assertEqual(delegate.main(["send", "ag-missing", "--task", "hi"]), 1)

        # H1 + L1: collect resolves canonical Id via inspect first and matches ls strictly by exact Id,
        # catching padded IDs, titles, prefix collisions, legacy labels, and missing ls entries.
        for agent_arg, ls_rows in (
            ("ag-nm ", [{"id": "ag-nm", "workspaceId": "wks_1", "labels": {"kind": "review"}}]),
            ("my unique title", [{"id": "ag-nm", "workspaceId": "wks_1", "labels": {"kind": "search"}}]),
            ("ag-nm", [{"id": "ag-nm-other", "workspaceId": "wks_1", "labels": {"kind": "exec"}}]),
            ("ag-nm", [{"id": "ag-nm", "workspaceId": "wks_1", "labels": {"role": "reviewer"}}]),
            ("ag-nm", []),
        ):
            with (
                mock.patch.object(delegate, "_inspect_agent", return_value={"Id": "ag-nm", "Status": "idle"}),
                mock.patch.object(delegate, "_ls_agents", return_value=ls_rows),
                contextlib.redirect_stderr(io.StringIO()),
            ):
                self.assertEqual(delegate.main(["collect", agent_arg]), 1)

        # M2 + M3: CLI collect marks incomplete when backgroundWork.count > 0, waitingOn > 0,
        # ls status != idle/closed, or nextTurnPending is True.
        fake_inspect = {"Id": "ag-bg", "Status": "idle", "PendingPermissions": []}
        fake_logs = {"items": [{"type": "assistant_message", "text": "partial"}]}
        for ls_extra in (
            {"backgroundWork": {"count": 1}, "waitingOn": 0},
            {"backgroundWork": {"count": 0}, "waitingOn": 1},
            {"status": "running", "backgroundWork": {"count": 0}, "waitingOn": 0},
            {"status": "idle", "nextTurnPending": True, "backgroundWork": {"count": 0}, "waitingOn": 0},
        ):
            buf = io.StringIO()
            with (
                mock.patch.object(delegate, "_inspect_agent", return_value=fake_inspect),
                mock.patch.object(
                    delegate,
                    "_ls_agents",
                    return_value=[{"id": "ag-bg", "workspaceId": "wks_1", "labels": {"kind": "exec"}, **ls_extra}],
                ),
                mock.patch.object(delegate, "_logs_agent", return_value=fake_logs),
                contextlib.redirect_stdout(buf),
            ):
                rc = delegate.main(["collect", "ag-bg"])
            self.assertEqual(rc, 2)
            payload = json.loads(buf.getvalue())
            self.assertFalse(payload["completed_normally"])

    def test_legacy_kind_rejected(self):
        cfg = self.tmp / "legacy.toml"
        cfg.write_text('[defaults]\nwrite = ["astra"]\n', encoding="utf-8")
        with self.assertRaisesRegex(delegate.DelegateError, "unknown task kind 'write'"):
            delegate.load_config(cfg)
        with contextlib.redirect_stderr(io.StringIO()) as err, self.assertRaises(SystemExit) as exc:
            delegate.main(["resolve", "--kind", "write", "--no-preflight"])
        self.assertEqual(exc.exception.code, 2)
        self.assertIn("invalid choice", err.getvalue())
        with contextlib.redirect_stderr(io.StringIO()) as err, mock.patch.object(delegate.subprocess, "run") as run:
            self.assertEqual(delegate.main(["run", "--kind", "write", "--base", "main", "--task", "edit"]), 1)
            self.assertIn("run accepts exec, search or review", err.getvalue())
            run.assert_not_called()

    def test_resolve_exec_workspace_previews(self):
        for flags in ([], ["--workspace", "wks_target"]):
            with self.subTest(flags=flags), contextlib.redirect_stdout(io.StringIO()) as out:
                self.assertEqual(delegate.main(["resolve", "--kind", "exec", "--no-preflight", *flags]), 0)
                preview = json.loads(out.getvalue())
                mcp = preview["mcp_create_agent"]
                self.assertEqual(mcp["labels"], {"kind": "exec"})
                self.assertTrue(mcp["title"].startswith("exec: "))
                create = preview["workspace_create_command_preview"]
                run = preview["command_preview"]
                self.assertIn("kind=exec", run)
                if flags:
                    self.assertIsNone(create)
                    self.assertEqual(mcp["workspaceId"], "wks_target")
                    self.assertIn("wks_target", run)
                else:
                    self.assertIn("--background", create)
                    self.assertIn("worktree", create)
                    self.assertIn("<created_workspace_id>", run)

    def test_resolve_exec_rejects_workspace_with_base(self):
        with contextlib.redirect_stderr(io.StringIO()) as err:
            rc = delegate.main(["resolve", "--kind", "exec", "--workspace", "wks_target", "--base", "main",
                                "--no-preflight"])
        self.assertEqual(rc, 1)
        self.assertIn("cannot use --base", err.getvalue())

    def test_run_exec_requires_identifiable_current_workspace(self):
        args = delegate.build_parser().parse_args(["run", "--kind", "exec", "--current-workspace", "--task", "check"])
        for env in ({}, {"PASEO_AGENT_ID": "unknown"}):
            with (
                self.subTest(env=env),
                mock.patch.dict(os.environ, env, clear=True),
                mock.patch.object(delegate, "_ls_agents", return_value=[{"id": "unknown-other", "workspaceId": "w"}]),
                mock.patch.object(delegate.subprocess, "run") as run,
                self.assertRaisesRegex(delegate.DelegateError, "--workspace <workspace_id>.*--base"),
            ):
                delegate.cmd_run(args)
            run.assert_not_called()

    def test_run_exec_reuses_workspace_without_worktree(self):
        args = ["run", "--kind", "exec", "--task", "check device", "--no-wait"]
        caller = {"id": "caller", "workspaceId": "wks_target", "cwd": str(self.tmp)}
        current = ["--current-workspace"]
        for flags, env, agents, expected_cwd in (
            (["--workspace", "wks_target"], {}, [], None),
            (current, {"PASEO_WORKSPACE_ID": " wks_target ", "PASEO_AGENT_CWD": str(self.tmp)}, [], str(self.tmp)),
            (current, {"PASEO_AGENT_ID": "caller"}, [caller], str(self.tmp)),
            (current, {"PASEO_WORKSPACE_ID": "wks_target"}, [], str(Path.cwd().resolve())),
            ([*current, "--cwd", str(self.tmp)], {"PASEO_WORKSPACE_ID": "wks_target", "PASEO_AGENT_CWD": "/other"},
             [], str(self.tmp)),
        ):
            with (
                self.subTest(flags=flags, env=env),
                mock.patch.dict(os.environ, {"XDG_CONFIG_HOME": str(self.tmp), **env}, clear=True),
                mock.patch.object(delegate, "preflight_target", return_value={}),
                mock.patch.object(delegate, "_ls_agents", return_value=agents),
                mock.patch.object(delegate, "_run_cmd") as create,
                mock.patch.object(delegate.subprocess, "run") as run,
                contextlib.redirect_stdout(io.StringIO()) as out,
            ):
                run.return_value = subprocess.CompletedProcess([], 0, '{"agentId":"ag"}', "")
                self.assertEqual(delegate.main([*args, *flags]), 0)
                result = json.loads(out.getvalue())
                self.assertEqual(result["workspace_id"], "wks_target")
                self.assertEqual(result["expected_cwd"], expected_cwd)
                create.assert_not_called()
                run.assert_called_once()
                cmd = run.call_args.args[0]
                self.assertIn("kind=exec", cmd)
                self.assertTrue(cmd[cmd.index("--title") + 1].startswith("exec: "))
                self.assertNotIn("--new-workspace", cmd)
                self.assertNotIn("--current-workspace", cmd)
                self.assertEqual(cmd[cmd.index("--workspace") + 1], "wks_target")

    def test_run_exec_checks_workspace_and_cwd_on_completion(self):
        cwd = str(self.tmp.resolve())
        env = {"XDG_CONFIG_HOME": cwd, "PASEO_WORKSPACE_ID": "wks_target", "PASEO_AGENT_CWD": cwd}
        prior = {"id": "prior", "workspaceId": "wks_target", "cwd": cwd}
        for flags in (["--workspace", "wks_target"], ["--current-workspace"]):
            for workspace_id, actual_cwd, expected_rc in (
                ("wks_target", cwd, 0),
                ("wks_other", cwd, 2),
                ("wks_target", "/other", 2),
            ):
                agent = {"id": "ag", "workspaceId": workspace_id, "status": "idle"}
                inspected = {"Id": "ag", "Status": "idle", "Cwd": actual_cwd}
                with (
                    self.subTest(flags=flags, workspace_id=workspace_id, actual_cwd=actual_cwd),
                    mock.patch.dict(os.environ, env, clear=True),
                    mock.patch.object(delegate, "preflight_target", return_value={}),
                    mock.patch.object(delegate, "_ls_agents", return_value=[prior, agent]),
                    mock.patch.object(delegate, "_inspect_agent", return_value=inspected),
                    mock.patch.object(delegate, "_logs_agent", return_value={
                        "items": [{"type": "assistant_message", "text": "done"}],
                    }),
                    mock.patch.object(delegate.subprocess, "run") as run,
                    contextlib.redirect_stdout(io.StringIO()) as out,
                ):
                    run.return_value = subprocess.CompletedProcess([], 0, '{"agentId":"ag"}', "")
                    rc = delegate.main(["run", "--kind", "exec", "--task", "check", *flags])
                    result = json.loads(out.getvalue())
                    self.assertEqual(rc, expected_rc)
                    self.assertEqual(result["completed_normally"], expected_rc == 0)
                    self.assertEqual(result["workspace_matches"], workspace_id == "wks_target")
                    self.assertEqual(result["cwd_matches"], actual_cwd == cwd)

    @mock.patch.object(delegate, "preflight_target", return_value={})
    def test_run_workspace_conflicts_and_missing_base(self, _preflight):
        def reject(kind, flags, message):
            with (
                self.subTest(kind=kind, flags=flags),
                mock.patch.object(delegate.subprocess, "run") as run,
                contextlib.redirect_stderr(io.StringIO()) as err,
            ):
                self.assertEqual(delegate.main(["run", "--kind", kind, "--task", "check", *flags]), 1)
                self.assertIn(message, err.getvalue())
                run.assert_not_called()

        reject("exec", [], "requires --base")
        reject("exec", ["--workspace", " "], "non-empty workspace ID")
        for kind in ("exec", "search", "review"):
            reject(kind, ["--workspace", "wks_target", "--current-workspace"], "mutually exclusive")
        for flags in (["--workspace", "wks_target"], ["--current-workspace"]):
            for flag in ("--base", "--new-branch"):
                reject("exec", [*flags, flag, "feature"], "cannot use --base or --new-branch")

    def test_timeout_recovery_cli_hidden_worktree_and_round_consistency(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")

        # L1: CLI and MCP agree on --round: reject on exec/search, default to round=1 on review.
        t_exec = delegate.resolve_target(cfg, kind="exec", model_query="astra")
        with self.assertRaises(delegate.DelegateError):
            delegate.build_run_command(t_exec, host=None, title="w", task="do", base_ref="origin/main", round_num=2)
        with self.assertRaises(delegate.DelegateError):
            delegate.build_mcp_create_agent_args(t_exec, round_num=1)

        t_rev = delegate.resolve_target(cfg, kind="review", model_query="astra")
        rev_cmd = delegate.build_run_command(t_rev, host=None, title="r", task="check", workspace_id="wks_1")
        self.assertIn("round=1", rev_cmd)

        # M3 + L2: CLI exec task creates a hidden --background worktree first (with or without --host).
        for mock_host in (None, "unix:///run/box/paseo.sock"):
            seen_cmds: list[list[str]] = []

            def fake_run_cmd_fn(cmd, *, cwd=None):
                seen_cmds.append(list(cmd))
                if "workspace" in cmd and "create" in cmd:
                    return mock.Mock(returncode=0, stdout='{"workspaceId": "wks_hidden_1", "cwd": "/hidden"}', stderr="")
                raise AssertionError(f"unexpected _run_cmd: {cmd}")

            with (
                mock.patch.object(delegate, "detect_paseo_host", return_value=mock_host),
                mock.patch.object(delegate, "select_target", return_value=(t_exec, None, [])),
                mock.patch.object(delegate, "_run_cmd", side_effect=fake_run_cmd_fn),
                mock.patch.object(
                    delegate.subprocess,
                    "run",
                    side_effect=lambda cmd, **kw: (
                        seen_cmds.append(list(cmd)),
                        mock.Mock(returncode=0, stdout='{"agentId": "ag-w1", "status": "idle"}', stderr=""),
                    )[1],
                ),
                mock.patch.object(
                    delegate,
                    "_inspect_agent",
                    return_value={"Id": "ag-w1", "Status": "idle", "PendingPermissions": [], "Cwd": "/hidden"},
                ),
                mock.patch.object(
                    delegate,
                    "_ls_agents",
                    return_value=[{"id": "ag-w1", "workspaceId": "wks_hidden_1", "status": "idle", "labels": {"kind": "exec"}}],
                ),
                mock.patch.object(
                    delegate,
                    "_logs_agent",
                    return_value={"items": [{"type": "assistant_message", "text": "done"}]},
                ),
                contextlib.redirect_stdout(io.StringIO()) as out,
            ):
                rc = delegate.main(["run", "--kind", "exec", "--base", "refs/remotes/origin/main", "--task", "implement"])
            self.assertEqual(rc, 0)
            result = json.loads(out.getvalue())
            self.assertIs(result["workspace_matches"], True)
            self.assertIs(result["cwd_matches"], True)
            expected_prefix = ["paseo", "--host", mock_host] if mock_host else ["paseo"]
            self.assertEqual(seen_cmds[0][: len(expected_prefix) + 2], [*expected_prefix, "workspace", "create"])
            self.assertIn("--background", seen_cmds[0])
            self.assertEqual(seen_cmds[1][: len(expected_prefix) + 1], [*expected_prefix, "run"])
            self.assertIn("--workspace", seen_cmds[1])
            self.assertIn("wks_hidden_1", seen_cmds[1])

        # M1: timed-out sync search run and send preserve before_snapshot (and before_item_count for send).
        repo = self.tmp / "timeout_repo"
        repo.mkdir()
        subprocess.run(["git", "-C", str(repo), "init", "-q"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.email", "t@example.com"], check=True)
        subprocess.run(["git", "-C", str(repo), "config", "user.name", "Test"], check=True)
        (repo / "x.txt").write_text("hi\n", encoding="utf-8")
        subprocess.run(["git", "-C", str(repo), "add", "x.txt"], check=True)
        subprocess.run(["git", "-C", str(repo), "commit", "-q", "-m", "init"], check=True)

        t_search = delegate.resolve_target(cfg, kind="search", model_query="astra")
        real_run = subprocess.run

        def fake_timeout_run(cmd, *args, **kwargs):
            if cmd and cmd[0] == "paseo":
                return mock.Mock(returncode=1, stdout='{"agentId": "ag-t1", "status": "timeout"}', stderr="")
            return real_run(cmd, *args, **kwargs)

        buf = io.StringIO()
        with (
            mock.patch.object(delegate, "select_target", return_value=(t_search, None, [])),
            mock.patch.object(delegate.subprocess, "run", side_effect=fake_timeout_run),
            mock.patch.object(
                delegate,
                "_inspect_agent",
                return_value={"Id": "ag-t1", "Status": "running", "Cwd": str(repo.resolve()), "PendingPermissions": []},
            ),
            mock.patch.object(
                delegate,
                "_ls_agents",
                return_value=[{"id": "ag-t1", "workspaceId": "wks_1", "status": "running", "labels": {"kind": "search"}}],
            ),
            mock.patch.object(delegate, "_logs_agent", return_value={"items": []}),
            contextlib.redirect_stdout(buf),
        ):
            rc = delegate.main(["run", "--kind", "search", "--current-workspace", "--cwd", str(repo), "--task", "find"])
        self.assertEqual(rc, 2)
        run_out = json.loads(buf.getvalue())
        self.assertIn("before_snapshot", run_out)
        self.assertEqual(run_out["before_snapshot"]["cwd"], str(repo.resolve()))

        buf2 = io.StringIO()
        with (
            mock.patch.object(delegate.subprocess, "run", side_effect=fake_timeout_run),
            mock.patch.object(
                delegate,
                "_inspect_agent",
                return_value={"Id": "ag-t1", "Status": "running", "Cwd": str(repo.resolve()), "PendingPermissions": []},
            ),
            mock.patch.object(
                delegate,
                "_ls_agents",
                return_value=[{"id": "ag-t1", "workspaceId": "wks_1", "status": "running", "labels": {"kind": "search"}}],
            ),
            mock.patch.object(delegate, "_logs_agent", return_value={"items": [{"type": "assistant_message", "text": "t1"}]}),
            contextlib.redirect_stdout(buf2),
        ):
            rc2 = delegate.main(["send", "ag-t1", "--task", "more"])
        self.assertEqual(rc2, 2)
        send_out = json.loads(buf2.getvalue())
        self.assertEqual(send_out["before_item_count"], 1)
        self.assertIn("before_snapshot", send_out)

        # M1 (collect error after timeout): run and send still emit recovery JSON (exit 2) when _logs_agent fails.
        buf3 = io.StringIO()
        with (
            mock.patch.object(delegate, "select_target", return_value=(t_search, None, [])),
            mock.patch.object(delegate.subprocess, "run", side_effect=fake_timeout_run),
            mock.patch.object(
                delegate,
                "_inspect_agent",
                return_value={"Id": "ag-t1", "Status": "running", "Cwd": str(repo.resolve()), "PendingPermissions": []},
            ),
            mock.patch.object(
                delegate,
                "_ls_agents",
                return_value=[{"id": "ag-t1", "workspaceId": "wks_1", "status": "running", "labels": {"kind": "search"}}],
            ),
            mock.patch.object(delegate, "_logs_agent", side_effect=delegate.DelegateError("timeline changed")),
            contextlib.redirect_stdout(buf3),
        ):
            rc3 = delegate.main(["run", "--kind", "search", "--current-workspace", "--cwd", str(repo), "--task", "find"])
        self.assertEqual(rc3, 2)
        run_err = json.loads(buf3.getvalue())
        self.assertEqual(run_err["agent_id"], "ag-t1")
        self.assertIn("timeline changed", run_err["collect_error"])
        self.assertIn("before_snapshot", run_err)

        buf4 = io.StringIO()
        with (
            mock.patch.object(delegate.subprocess, "run", side_effect=fake_timeout_run),
            mock.patch.object(
                delegate,
                "_inspect_agent",
                return_value={"Id": "ag-t1", "Status": "running", "Cwd": str(repo.resolve()), "PendingPermissions": []},
            ),
            mock.patch.object(
                delegate,
                "_ls_agents",
                return_value=[{"id": "ag-t1", "workspaceId": "wks_1", "status": "running", "labels": {"kind": "search"}}],
            ),
            mock.patch.object(
                delegate,
                "_logs_agent",
                side_effect=[{"items": [{"type": "assistant_message", "text": "t1"}]}, delegate.DelegateError("timeline changed")],
            ),
            contextlib.redirect_stdout(buf4),
        ):
            rc4 = delegate.main(["send", "ag-t1", "--task", "more"])
        self.assertEqual(rc4, 2)
        send_err = json.loads(buf4.getvalue())
        self.assertEqual(send_err["agent_id"], "ag-t1")
        self.assertEqual(send_err["before_item_count"], 1)
        self.assertIn("timeline changed", send_err["collect_error"])
        self.assertIn("before_snapshot", send_err)

    def test_optional_effort_for_modeless_thinking_providers(self):
        cfg_file = self.tmp / "models.toml"
        cfg_file.write_text(
            '[harnesses.qoder]\n'
            'read_mode = "plan"\n'
            'write_mode = "auto"\n'
            'read_guarantee = "soft"\n'
            '\n'
            '[models."qoder-ultimate"]\n'
            'harness = "qoder"\n'
            'model = "ultimate"\n'
            '\n'
            '[models."qoder-df"]\n'
            'harness = "qoder"\n'
            'model = "dfmodel"\n'
            'effort = ""\n'
            '\n'
            '[models."gpt-6.3-astra".harnesses.qoder]\n'
            'model = "astra"\n'
            'effort = ""\n'
            '\n'
            '[models."gemini-4-neon"]\n'
            'harness = "qoder"\n'
            'model = "neon"\n'
            'effort = ""\n',
            encoding="utf-8",
        )
        cfg = delegate.load_config(cfg_file)
        t_ult = delegate.resolve_target(cfg, kind="review", model_query="qoder-ultimate")
        self.assertEqual(t_ult.effort, "")
        mcp = delegate.build_mcp_create_agent_args(t_ult, workspace_id="wks_1", round_num=1)
        self.assertNotIn("thinkingOptionId", mcp["settings"])
        cmd = delegate.build_run_command(t_ult, host=None, title="R1", task="check", workspace_id="wks_1", round_num=1)
        self.assertNotIn("--thinking", cmd)

        t_df = delegate.resolve_target(cfg, kind="review", model_query="qoder-df")
        self.assertEqual(t_df.effort, "")

        # Built-in model overridden with effort = "" clears its inherited built-in effort.
        t_neon = delegate.resolve_target(cfg, kind="review", model_query="gemini-4-neon")
        self.assertEqual(t_neon.effort, "")
        self.assertNotIn("thinkingOptionId", delegate.build_mcp_create_agent_args(t_neon)["settings"])

        # Per-harness empty effort clears base effort ("xhigh").
        t_override = delegate.resolve_target(cfg, kind="review", model_query="astra", harness="qoder")
        self.assertEqual(t_override.effort, "")

        # Preflight succeeds when provider reports thinkingOptionIds = None.
        def fake_run(cmd, *, check=True):
            if "models" in cmd:
                return mock.Mock(returncode=0, stdout=json.dumps([{"id": "ultimate", "thinkingOptionIds": None}]), stderr="")
            return mock.Mock(returncode=0, stdout=json.dumps([{"provider": "qoder", "status": "available", "label": "qoder"}]), stderr="")

        with mock.patch.object(delegate, "_run_cmd", side_effect=fake_run):
            pf = delegate.preflight_target(t_ult, host=None, allow_host_provider=False)
        self.assertEqual(pf["supported_thinking"], [])

    def test_preflight_retries_loading_provider_and_fails_fast_otherwise(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        target = delegate.resolve_target(
            cfg,
            kind="review",
            model_query="neon",
            harness="opencode",
            provider_model_id="custom/model-a",
        )

        ls_loading = subprocess.CompletedProcess(
            [], 0, json.dumps([{"provider": "opencode", "status": "loading", "label": "OpenCode"}]), ""
        )
        ls_ready = subprocess.CompletedProcess(
            [], 0, json.dumps([{"provider": "opencode", "status": "available", "label": "OpenCode"}]), ""
        )
        models_ready = subprocess.CompletedProcess(
            [], 0, json.dumps([{"id": "custom/model-a", "thinkingOptionIds": ["high"]}]), ""
        )

        # Transient loading state recovers once provider warmup finishes.
        with (
            mock.patch.object(
                delegate,
                "_run_cmd",
                side_effect=[ls_loading, ls_loading, ls_ready, models_ready],
            ) as run_cmd,
            mock.patch.object(delegate.time, "sleep") as sleep,
        ):
            pf = delegate.preflight_target(target, host=None, allow_host_provider=False)
        self.assertEqual(pf["provider_label"], "OpenCode")
        self.assertEqual(pf["supported_thinking"], ["high"])
        self.assertEqual(run_cmd.call_count, 4)
        self.assertEqual([c.args[0] for c in sleep.call_args_list], [0.5, 1.0])

        # Exhausting the retry budget while still loading raises the loading error.
        with (
            mock.patch.object(delegate, "_run_cmd", side_effect=[ls_loading] * 5),
            mock.patch.object(delegate.time, "sleep") as sleep,
            self.assertRaisesRegex(delegate.DelegateError, r"status='loading'"),
        ):
            delegate.preflight_target(target, host=None, allow_host_provider=False)
        self.assertEqual(
            [c.args[0] for c in sleep.call_args_list],
            list(delegate.PREFLIGHT_RETRY_DELAYS),
        )

        # Host-privileged providers fail immediately even while loading (no retry sleep).
        ls_host_loading = subprocess.CompletedProcess(
            [], 0, json.dumps([{"provider": "opencode", "status": "loading", "label": "宿主 OpenCode"}]), ""
        )
        host_target = delegate.resolve_target(
            cfg,
            kind="review",
            model_query="astra",
            harness="codex-host",
            provider_model_id="gpt-6.3-astra",
            mode="auto",
        )
        ls_codex_host_loading = subprocess.CompletedProcess(
            [], 0, json.dumps([{"provider": "codex-host", "status": "loading", "label": "Codex"}]), ""
        )
        for label, tgt, resp in (
            ("host-label-loading", target, ls_host_loading),
            ("host-suffix-loading", host_target, ls_codex_host_loading),
        ):
            with (
                self.subTest(host_guard=label),
                mock.patch.object(delegate, "_run_cmd", side_effect=[resp]),
                mock.patch.object(delegate.time, "sleep") as sleep,
                self.assertRaisesRegex(delegate.DelegateError, r"host-privileged"),
            ):
                delegate.preflight_target(tgt, host=None, allow_host_provider=False)
            sleep.assert_not_called()

        # Permanent, cached-catalog, JSON, CLI, and effort errors fail immediately without sleeping.
        ls_unavail = subprocess.CompletedProcess(
            [], 0, json.dumps([{"provider": "opencode", "status": "unavailable", "label": "OpenCode"}]), ""
        )
        models_missing = subprocess.CompletedProcess([], 0, json.dumps([{"id": "other/model"}]), "")
        models_bad_effort = subprocess.CompletedProcess(
            [], 0, json.dumps([{"id": "custom/model-a", "thinkingOptionIds": ["low"]}]), ""
        )
        models_bad_json = subprocess.CompletedProcess([], 0, "{bad", "")
        for label, responses, err_re in (
            ("missing-provider", [subprocess.CompletedProcess([], 0, "[]", "")], r"not found in Paseo"),
            ("unavailable-provider", [ls_unavail], r"status='unavailable'"),
            ("model-missing", [ls_ready, models_missing], r"not found under provider 'opencode'"),
            ("models-error", [ls_ready, delegate.DelegateError("command failed (exit 1)")], r"command failed"),
            ("unsupported-effort", [ls_ready, models_bad_effort], r"effort 'high' is not supported"),
            ("bad-models-json", [ls_ready, models_bad_json], r"non-JSON"),
            ("missing-cli", [delegate.DelegateError("command not found: 'paseo'")], r"command not found"),
        ):
            with (
                self.subTest(fail_fast=label),
                mock.patch.object(delegate, "_run_cmd", side_effect=responses),
                mock.patch.object(delegate.time, "sleep") as sleep,
                self.assertRaisesRegex(delegate.DelegateError, err_re),
            ):
                delegate.preflight_target(target, host=None, allow_host_provider=False)
            sleep.assert_not_called()

    def test_parallel_fanout_defaults_fallback_dedup_and_search_flatten(self):
        cfg_file = self.tmp / "models.toml"
        cfg_file.write_text(
            '[harnesses.qoder]\n'
            'read_mode = "plan"\n'
            'write_mode = "auto"\n'
            '\n'
            '[models."qoder-ultimate"]\n'
            'harness = "qoder"\n'
            'model = "ultimate"\n'
            '\n'
            '[models."qoder-df"]\n'
            'harness = "qoder"\n'
            'model = "dfmodel"\n'
            '\n'
            '[defaults]\n'
            'review = [\n'
            '  ["qoder-ultimate", "gpt-6.3-astra"],\n'
            '  ["qoder-df", "gpt-6.3-astra", "claude-opus-5-5"],\n'
            ']\n',
            encoding="utf-8",
        )
        cfg = delegate.load_config(cfg_file)
        # search inherits review flattened into a single fallback list (no surprise fan-out).
        self.assertEqual(
            cfg["defaults"]["search"],
            ["qoder-ultimate", "gpt-6.3-astra", "qoder-df", "claude-opus-5-5"],
        )

        # Explicit avoid_family reorders each nested slot independently while keeping fallbacks.
        self.assertEqual(
            [
                [c.logical_model for c in slot]
                for slot in delegate.order_default_slots(cfg, kind="review", avoid_family="qoder")
            ],
            [
                ["gpt-6.3-astra", "qoder-ultimate"],
                ["gpt-6.3-astra", "claude-opus-5-5", "qoder-df"],
            ],
        )

        # Slot 1 falls back to gpt-6.3-astra; slot 2 skips unavailable qoder-df AND skips
        # already-selected gpt-6.3-astra, landing on claude-opus-5-5.
        def fake_preflight(target, *, host, allow_host_provider):
            if target.harness == "qoder":
                raise delegate.DelegateError("qoder unavailable")
            return {"provider_label": "sandbox", "is_host_provider": False, "supported_thinking": [target.effort]}

        with mock.patch.object(delegate, "preflight_target", side_effect=fake_preflight):
            targets, preflights, skipped = delegate.select_targets(
                cfg,
                kind="review",
                model_queries=None,
                effort=None,
                harness=None,
                provider_model_id=None,
                mode=None,
                avoid_family=None,
                host=None,
                allow_host_provider=False,
                no_preflight=False,
            )
        self.assertEqual([t.logical_model for t in targets], ["gpt-6.3-astra", "claude-opus-5-5"])
        self.assertEqual(len(preflights), 2)
        self.assertTrue(any(s["model"] == "gpt-6.3-astra" and s.get("slot") == 2 for s in skipped))

        # Candidate-level resolution failure (e.g. --harness codex without mapping for opus)
        # is recorded in skipped_candidates instead of aborting the whole batch.
        harness_cfg_file = self.tmp / "harness_skip.toml"
        harness_cfg_file.write_text(
            '[defaults]\nreview = [["astra"], ["opus", "sol"]]\n',
            encoding="utf-8",
        )
        harness_cfg = delegate.load_config(harness_cfg_file)
        t_h, _, skipped_h = delegate.select_targets(
            harness_cfg,
            kind="review",
            model_queries=None,
            effort=None,
            harness="codex",
            provider_model_id=None,
            mode=None,
            avoid_family="",
            host=None,
            allow_host_provider=False,
            no_preflight=True,
        )
        self.assertEqual([t.logical_model for t in t_h], ["gpt-6.3-astra", "gpt-6.2-sol"])
        self.assertTrue(any(s["model"] == "opus" and s.get("slot") == 2 for s in skipped_h))

        # Graceful degradation when one slot has no available candidate at all.
        def only_astra(target, *, host, allow_host_provider):
            if target.logical_model != "gpt-6.3-astra":
                raise delegate.DelegateError("unavailable")
            return {"provider_label": "sandbox", "is_host_provider": False, "supported_thinking": ["xhigh"]}

        with mock.patch.object(delegate, "preflight_target", side_effect=only_astra):
            targets_deg, _, _ = delegate.select_targets(
                cfg,
                kind="review",
                model_queries=None,
                effort=None,
                harness=None,
                provider_model_id=None,
                mode=None,
                avoid_family=None,
                host=None,
                allow_host_provider=False,
                no_preflight=False,
            )
        self.assertEqual([t.logical_model for t in targets_deg], ["gpt-6.3-astra"])

        # Multi-slot defaults on exec are rejected.
        bad_cfg = self.tmp / "bad_exec.toml"
        bad_cfg.write_text('[defaults]\nexec = [["astra"], ["opus"]]\n', encoding="utf-8")
        with self.assertRaises(delegate.DelegateError) as ctx:
            delegate.load_config(bad_cfg)
        self.assertIn("parallel fan-out", str(ctx.exception))

        # Mixed string and list in [defaults] is rejected.
        mixed_cfg = self.tmp / "mixed.toml"
        mixed_cfg.write_text('[defaults]\nreview = ["astra", ["opus"]]\n', encoding="utf-8")
        with self.assertRaises(delegate.DelegateError):
            delegate.load_config(mixed_cfg)

    def test_resolve_cli_parallel_fanout_and_explicit_model_overrides(self):
        cfg_file = self.tmp / "models.toml"
        cfg_file.write_text(
            '[harnesses.qoder]\n'
            'read_mode = "plan"\n'
            'write_mode = "auto"\n'
            '\n'
            '[models."qoder-ultimate"]\n'
            'harness = "qoder"\n'
            'model = "ultimate"\n'
            '\n'
            '[models."qoder-df"]\n'
            'harness = "qoder"\n'
            'model = "dfmodel"\n'
            '\n'
            '[defaults]\n'
            'review = [["qoder-ultimate"], ["qoder-df"]]\n',
            encoding="utf-8",
        )

        # Default review resolve produces 2 fan-out payloads with distinct titles.
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            rc = delegate.main([
                "resolve",
                "--kind", "review",
                "--round", "1",
                "--workspace", "wks_9",
                "--title", "review R1: PR #9",
                "--config", str(cfg_file),
                "--no-preflight",
            ])
        self.assertEqual(rc, 0)
        out = json.loads(buf.getvalue())
        self.assertTrue(out["fanout"])
        self.assertIsNone(out["target"])
        self.assertIsNone(out["mcp_create_agent"])
        self.assertEqual([t["logical_model"] for t in out["targets"]], ["qoder-ultimate", "qoder-df"])
        self.assertEqual(
            [m["title"] for m in out["mcp_create_agents"]],
            ["review R1: PR #9 (qoder-ultimate)", "review R1: PR #9 (qoder-df)"],
        )
        self.assertEqual(
            [m["provider"] for m in out["mcp_create_agents"]],
            ["qoder/ultimate", "qoder/dfmodel"],
        )
        self.assertNotIn("thinkingOptionId", out["mcp_create_agents"][0]["settings"])

        # Explicit single --model overrides default fan-out and populates singular fields.
        buf_single = io.StringIO()
        with contextlib.redirect_stdout(buf_single):
            rc_s = delegate.main([
                "resolve",
                "--kind", "review",
                "--model", "opus",
                "--config", str(cfg_file),
                "--no-preflight",
            ])
        self.assertEqual(rc_s, 0)
        out_s = json.loads(buf_single.getvalue())
        self.assertFalse(out_s["fanout"])
        self.assertEqual(out_s["target"]["logical_model"], "claude-opus-5-5")
        self.assertEqual(out_s["mcp_create_agent"]["provider"], "claude/claude-opus-5-5")
        self.assertEqual(len(out_s["mcp_create_agents"]), 1)

        # Explicit repeated --model triggers fan-out on search/review and ignores --avoid-family.
        buf_multi = io.StringIO()
        with contextlib.redirect_stdout(buf_multi):
            rc_m = delegate.main([
                "resolve",
                "--kind", "review",
                "--model", "astra",
                "--model", "opus",
                "--avoid-family", "openai",
                "--config", str(cfg_file),
                "--no-preflight",
            ])
        self.assertEqual(rc_m, 0)
        out_m = json.loads(buf_multi.getvalue())
        self.assertTrue(out_m["fanout"])
        self.assertEqual([t["logical_model"] for t in out_m["targets"]], ["gpt-6.3-astra", "claude-opus-5-5"])

        # Long custom title in fan-out mode trims the base prefix to stay within 60 UTF-16 code units.
        buf_long = io.StringIO()
        with contextlib.redirect_stdout(buf_long):
            rc_long = delegate.main([
                "resolve",
                "--kind", "review",
                "--model", "astra",
                "--model", "opus",
                "--title", "x" * 48,
                "--config", str(cfg_file),
                "--no-preflight",
            ])
        self.assertEqual(rc_long, 0)
        out_long = json.loads(buf_long.getvalue())
        for m in out_long["mcp_create_agents"]:
            self.assertLessEqual(len(m["title"].encode("utf-16-le")) // 2, 60)
        self.assertTrue(out_long["mcp_create_agents"][0]["title"].endswith(" (gpt-6.3-astra)"))
        self.assertTrue(out_long["mcp_create_agents"][1]["title"].endswith(" (claude-opus-5-5)"))

        with contextlib.redirect_stderr(io.StringIO()):
            self.assertEqual(
                delegate.main([
                    "resolve", "--kind", "exec", "--model", "astra", "--model", "opus",
                    "--config", str(cfg_file), "--no-preflight",
                ]),
                1,
            )
            self.assertEqual(
                delegate.main([
                    "resolve", "--kind", "review", "--model", "astra", "--model", "gpt",
                    "--config", str(cfg_file), "--no-preflight",
                ]),
                1,
            )
            self.assertEqual(
                delegate.main([
                    "run", "--kind", "review", "--model", "astra", "--model", "opus",
                    "--config", str(cfg_file), "--task", "check",
                ]),
                1,
            )


class SpawnTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.config = self.tmp / "models.toml"
        self.caller = {
            "PASEO_AGENT_ID": "caller",
            "PASEO_WORKSPACE_ID": "caller-workspace",
            "PASEO_AGENT_CWD": "/caller",
        }
        self.env = {"XDG_CONFIG_HOME": str(self.tmp), "PASEO_HOST": "test-daemon"}
        self.enterContext(mock.patch.dict(os.environ, {**self.env, **self.caller}, clear=True))
        self.paseo = self.enterContext(mock.patch.object(delegate.subprocess, "run"))
        self.resolve = ["resolve", "--kind", "spawn", "--no-preflight", "--config", str(self.config)]
        self.spawn = ["spawn", "--task", "Start here"]

    def cli(self, args, *, error=None):
        stdout, stderr = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
            rc = delegate.main(args)
        if error:
            self.assertEqual(rc, 1)
            self.assertIn(error, stderr.getvalue())
            self.assertEqual(stdout.getvalue(), "")
            return stderr.getvalue()
        else:
            self.assertEqual(rc, 0, stderr.getvalue())
            return json.loads(stdout.getvalue())

    def responses(self, *payloads):
        self.paseo.reset_mock()
        self.paseo.side_effect = [
            p if isinstance(p, (Exception, subprocess.CompletedProcess))
            else subprocess.CompletedProcess([], 0, json.dumps(p), "")
            for p in payloads
        ]

    def commands(self, host="test-daemon"):
        commands = []
        for call in self.paseo.call_args_list:
            cmd = call.args[0]
            self.assertEqual(cmd[:3], ["paseo", "--host", host])
            if cmd[3] in ("workspace", "run", "agent"):
                self.assertEqual(call.kwargs["env"], self.env)
            commands.append(cmd[3:])
        self.assertEqual(dict(os.environ), {**self.env, **self.caller})
        return commands

    def test_defaults_and_visible_previews(self):
        defaults = delegate.load_config(self.config)["defaults"]
        self.assertEqual(defaults["spawn"], ["gemini-4-neon", "claude-opus-5-5", "gpt-6.3-astra"])
        self.assertNotEqual(defaults["spawn"], defaults["exec"])
        out = self.cli(self.resolve)
        self.assertFalse(out["fanout"])
        self.assertEqual(out["target"]["mode"], "full-access")
        agent = out["mcp_create_agent"]
        self.assertEqual(agent["settings"]["modeId"], "full-access")
        self.assertEqual(agent["title"], "session: gemini-4-neon")
        self.assertIs(agent["background"], False)
        self.assertIs(agent["notifyOnFinish"], False)
        self.assertEqual(agent["labels"], {})
        create = out["workspace_create_command_preview"]
        self.assertIn("--no-background", create)
        self.assertNotIn("--background", create)
        run = out["command_preview"]
        self.assertIn("run", run)
        self.assertIn("--no-wait", run)
        self.assertIn("<created_workspace_id>", run)
        self.assertIn(agent["title"], run)
        self.assertNotIn("--wait-timeout", run)
        self.assertNotIn("--label", run)

        self.config.write_text('[defaults]\nspawn = ["sol", "opus"]\n', encoding="utf-8")
        out = self.cli([*self.resolve, "--workspace", "visible"])
        self.assertEqual(out["target"]["logical_model"], "gpt-6.2-sol")
        self.assertIsNone(out["workspace_create_command_preview"])
        self.assertIn("visible", out["command_preview"])
        out = self.cli([*self.resolve, "--avoid-family", "openai"])
        self.assertEqual(out["target"]["logical_model"], "claude-opus-5-5")
        self.cli([*self.resolve, "--model", "sol", "--harness", "test-host",
                  "--provider-model-id", "model", "--mode", "edit"], error="host-privileged")
        self.paseo.assert_not_called()

    def test_single_target_only(self):
        self.cli([*self.resolve, "--model", "opus", "--model", "sol"], error="multiple --model")
        self.cli([*self.spawn, "--base", "main", "--model", "opus", "--model", "sol"],
                 error="at most one --model")
        self.config.write_text('[defaults]\nspawn = [["sol"], ["opus"]]\n', encoding="utf-8")
        self.cli(self.resolve, error="parallel fan-out")
        self.paseo.assert_not_called()

    def test_delegation_commands_reject_main_sessions(self):
        self.cli(["run", "--kind", "spawn", "--task", "start"], error="delegate.py spawn")
        self.paseo.assert_not_called()
        for labels in ({}, {"kind": "spawn"}):
            for args in (["collect", "a"], ["collect", "a", "--wait"], ["send", "a", "--task", "continue"]):
                with self.subTest(labels=labels, args=args):
                    self.responses({"Id": "a"}, [{"id": "a", "labels": labels}])
                    self.cli(args, error="missing or unsupported kind label")
                    self.assertEqual([cmd[0] for cmd in self.commands()], ["inspect", "ls"])

    def test_collect_checks_workspace_even_when_cwd_matches(self):
        entry = {"id": "ag", "labels": {"kind": "exec"}, "workspaceId": "target"}
        for actual_id, expected_rc in (("target", 0), ("other", 2)):
            with self.subTest(actual_id=actual_id), contextlib.redirect_stdout(io.StringIO()) as stdout:
                self.responses(
                    {"Id": "ag", "Status": "running"}, [entry],
                    {"status": "idle"},
                    {"Id": "ag", "Status": "idle", "Cwd": str(self.tmp)}, [{**entry, "workspaceId": actual_id}],
                    {"items": [{"type": "assistant_message", "text": "done"}]},
                )
                rc = delegate.main(["collect", "ag", "--wait", "--cwd", str(self.tmp), "--workspace", " target "])
                result = json.loads(stdout.getvalue())
                self.assertEqual(rc, expected_rc)
                self.assertIs(result["cwd_matches"], True)
                self.assertEqual(result["expected_workspace_id"], "target")
                self.assertEqual(result["workspace_id"], actual_id)
                self.assertIs(result["workspace_matches"], actual_id == "target")
                self.assertIs(result["completed_normally"], expected_rc == 0)

    def test_collect_rejects_blank_workspace_before_inspection(self):
        args = delegate.build_parser().parse_args(["collect", "ag", "--workspace", "   "])
        with self.assertRaisesRegex(delegate.DelegateError, "--workspace requires a non-empty workspace ID"):
            delegate.cmd_collect(args)
        self.paseo.assert_not_called()

    def test_collect_wait_checks_kind_first_then_refreshes_status(self):
        entry = {"id": "ag-full", "labels": {"kind": "exec"}}
        self.responses(
            {"Id": "ag-full", "Status": "running"}, [{**entry, "status": "running"}],
            {"status": "idle"},
            {"Id": "ag-full", "Status": "idle"}, [{**entry, "status": "idle"}],
            {"items": [{"type": "assistant_message", "text": "done"}]},
        )
        out = self.cli(["collect", "ag", "--wait"])
        self.assertEqual(self.commands()[2], ["wait", "--json", "ag-full"])
        self.assertTrue(out["completed_normally"])

    def test_new_worktree_preflight_fallback_and_launch(self):
        providers = [{"provider": "claude", "status": "available"}]
        self.responses(
            providers, providers, [{"id": "claude-opus-5-5", "thinkingOptionIds": ["high"]}],
            {"workspaceId": "w", "cwd": "/new"}, {"agentId": "a"}, {"Id": "a", "ParentAgentId": None},
        )
        out = self.cli([
            *self.spawn, "--host", "example", "--base", "refs/heads/main", "--new-branch", " feature ",
            "--path", " /source ", "--project", " p ",
        ])
        ls1, ls2, models, create, run, inspect = self.commands(host="example")
        self.assertEqual(ls1, ["provider", "ls", "--json"])
        self.assertEqual(ls2, ls1)
        self.assertEqual(models, ["provider", "models", "claude", "--thinking", "--json"])
        self.assertEqual(create[:5], ["workspace", "create", "--json", "--isolation", "worktree"])
        self.assertIn("--no-background", create)
        self.assertNotIn("--background", create)
        for flag, value in (("--base", "refs/heads/main"), ("--new-branch", "feature"),
                            ("--path", "/source"), ("--project", "p")):
            self.assertEqual(create[create.index(flag) + 1], value)
        self.assertEqual(run, [
            "run", "--json", "--no-wait", "--workspace", "w", "--provider", "claude",
            "--model", "claude-opus-5-5", "--thinking", "high", "--mode", "acceptEdits",
            "--title", "session: claude-opus-5-5", "Start here",
        ])
        self.assertEqual(inspect, ["inspect", "a", "--json"])
        self.assertEqual(out["agent_id"], "a")
        self.assertEqual(out["workspace_id"], "w")
        self.assertEqual(out["cwd"], "/new")
        self.assertEqual(out["title"], "session: claude-opus-5-5")
        self.assertIsNone(out["parent_agent_id"])
        self.assertIs(out["detached"], False)
        self.assertIs(out["created_workspace"], True)
        self.assertEqual(out["target"]["kind"], "spawn")
        self.assertEqual(out["skipped_candidates"][0]["model"], "gemini-4-neon")
        self.assertEqual(out["run_payload"], {"agentId": "a"})

    def test_existing_workspace_and_overrides(self):
        self.responses(
            [{"provider": "pi", "status": "available"}], [{"id": "custom"}],
            [{"workspaceId": "visible", "background": False, "cwd": "/existing"}],
            {"agentId": "a"}, {"Id": "a", "ParentAgentId": None},
        )
        brief = self.tmp / "brief.md"
        brief.write_text("Continue here", encoding="utf-8")
        out = self.cli([
            "spawn", "--workspace", "visible", "--task-file", str(brief), "--title", "  Next  ",
            "--model", "opus", "--harness", "pi", "--provider-model-id", "custom",
            "--mode", "", "--effort", "",
        ])
        _, _, listing, run, inspect = self.commands()
        self.assertEqual(listing, ["workspace", "ls", "--background", "--json"])
        self.assertEqual(run, [
            "run", "--json", "--no-wait", "--workspace", "visible", "--provider", "pi",
            "--model", "custom", "--title", "Next", "Continue here",
        ])
        self.assertEqual(inspect, ["inspect", "a", "--json"])
        self.assertIs(out["created_workspace"], False)
        self.assertEqual(out["cwd"], "/existing")

    @mock.patch.object(delegate, "preflight_target", return_value={})
    def test_existing_workspace_requires_exact_id_and_explicit_visibility(self, _preflight):
        for entry, error in (
            ({"workspaceId": "w-other", "background": False}, "not found"),
            ({"workspaceId": "w", "background": True}, "not confirmed visible"),
            ({"workspaceId": "w", "background": 0}, "not confirmed visible"),
            ({"workspaceId": "w"}, "not confirmed visible"),
        ):
            with self.subTest(entry=entry):
                self.responses([entry])
                self.cli([*self.spawn, "--workspace", "w"], error=error)
                self.assertEqual(self.commands(), [["workspace", "ls", "--background", "--json"]])

    @mock.patch.object(delegate, "preflight_target", return_value={})
    def test_local_detach_and_reinspect(self, _preflight):
        for parent in (None, "caller"):
            with self.subTest(parent=parent):
                self.responses(
                    {"workspaceId": "w"}, {"agentId": "a"}, {"Id": "a", "ParentAgentId": "caller"},
                    {}, {"Id": "a", "ParentAgentId": parent},
                )
                out = self.cli(
                    [*self.spawn, "--isolation", "local", "--path", "/checkout", "--project", "p"],
                    error="still has a ParentAgentId" if parent else None,
                )
                create, _, first, detach, second = self.commands()
                self.assertIn("--no-background", create)
                self.assertEqual(create[create.index("--isolation") + 1], "local")
                self.assertEqual(create[create.index("--path") + 1], "/checkout")
                self.assertEqual(create[create.index("--project") + 1], "p")
                self.assertNotIn("--base", create)
                self.assertNotIn("--mode", create)
                self.assertEqual(first, ["inspect", "a", "--json"])
                self.assertEqual(detach, ["agent", "detach", "a"])
                self.assertEqual(second, first)
                if not parent:
                    self.assertIs(out["detached"], True)
                    self.assertIsNone(out["parent_agent_id"])
                else:
                    self.assertIn("agent_id='a'", out)
                    self.assertIn("workspace_id='w'", out)

    @mock.patch.object(delegate, "preflight_target", return_value={})
    def test_failure_archives_verified_empty_new_worktree(self, _preflight):
        for failure, error in (
            (subprocess.CompletedProcess([], 1, "", "launch refused"), "launch refused"),
            ({}, "did not return an agent id"),
            (subprocess.CompletedProcess([], 0, "invalid", ""), "non-JSON"),
        ):
            with self.subTest(error=error):
                self.responses({"workspaceId": "new"}, failure, [{"workspaceId": "other"}], {})
                message = self.cli([*self.spawn, "--base", "main"], error=error)
                self.assertIn("workspace_id='new'", message)
                create, run, listing, archive = self.commands()
                self.assertEqual(create[:2], ["workspace", "create"])
                self.assertEqual(run[0], "run")
                self.assertEqual(listing, ["ls", "-g", "-a", "--json"])
                self.assertEqual(archive, ["workspace", "archive", "new"])
        self.responses({"workspaceId": "new"}, {}, [], OSError("archive failed"))
        self.cli([*self.spawn, "--base", "main"], error="did not return an agent id")
        self.assertEqual(self.commands()[-1], ["workspace", "archive", "new"])

    @mock.patch.object(delegate, "preflight_target", return_value={})
    def test_launch_error_keeps_workspace_and_diagnostics(self, _preflight):
        new = {"workspaceId": "new"}
        stderr = "  provider unavailable: Start here " + "x" * 400 + "truncated"
        failure = subprocess.CompletedProcess([], 2, "invalid", stderr)
        with_id = subprocess.CompletedProcess([], 2, '{"agentId":"agent-1"}', stderr)
        worktree = ["--base", "main"]
        for args, responses, expected_commands, known_id in (
            (worktree, [new, with_id], ["workspace", "run"], True),
            (worktree, [new, failure, [{"workspaceId": "new", "id": "agent-1"}]], ["workspace", "run", "ls"], True),
            (worktree, [new, failure, OSError("offline")], ["workspace", "run", "ls"], False),
            (worktree, [new, failure, [{}]], ["workspace", "run", "ls"], False),
            (["--isolation", "local", "--path", "/repo"], [new, failure], ["workspace", "run"], False),
            (["--workspace", "new"], [[{**new, "background": False}], failure], ["workspace", "run"], False),
        ):
            with self.subTest(args=args, responses=responses):
                self.responses(*responses)
                message = self.cli([*self.spawn, *args], error="exit 2")
                self.assertEqual([cmd[0] for cmd in self.commands()], expected_commands)
                self.assertIn("workspace_id='new'", message)
                if known_id:
                    self.assertIn("agent_id='agent-1'", message)
                self.assertIn("provider unavailable:", message)
                self.assertNotIn("Start here", message)
                self.assertNotIn("--provider", message)
                self.assertNotIn("truncated", message)
                self.assertLessEqual(len(message.split("exit 2) ")[1].strip()), 400)

    @mock.patch.object(delegate, "preflight_target", return_value={})
    def test_verification_errors_keep_both_ids_before_and_after_detach(self, _preflight):
        launch = [{"workspaceId": "new"}, {"agentId": "agent-1"}]
        attached = {"Id": "agent-1", "ParentAgentId": "caller"}
        detached = {"Id": "agent-1", "ParentAgentId": None}
        for result, error in (
            ({"ParentAgentId": None}, "no valid Id"),
            ({**detached, "Id": " "}, "no valid Id"),
            ({**detached, "Id": 42}, "no valid Id"),
            ({"Id": "agent-1"}, "omitted ParentAgentId"),
            ({**detached, "Status": " Error "}, "status is error"),
            ({**detached, "Status": "archived"}, "status is archived"),
            ({**detached, "ArchivedAt": "timestamp"}, "ArchivedAt"),
            (OSError("inspect failed"), "inspect failed"),
        ):
            for before in ([], [attached, {}]):
                with self.subTest(result=result, after_detach=bool(before)):
                    self.responses(*launch, *before, result)
                    message = self.cli([*self.spawn, "--base", "main"], error=error)
                    self.assertIn("agent_id='agent-1'", message)
                    self.assertIn("workspace_id='new'", message)
                    self.assertEqual(self.commands()[-1], ["inspect", "agent-1", "--json"])
        self.responses(*launch, attached, subprocess.CompletedProcess([], 1, "", "detach failed"))
        message = self.cli([*self.spawn, "--base", "main"], error="detach failed")
        self.assertIn("agent_id='agent-1'", message)
        self.assertIn("workspace_id='new'", message)
        self.assertEqual(self.commands()[-1], ["agent", "detach", "agent-1"])

    @mock.patch.object(delegate, "preflight_target", return_value={})
    def test_invalid_arguments(self, _preflight):
        self.cli([*self.spawn, "--workspace", "  "], error="non-empty workspace ID")
        for flag, value in (("--isolation", "local"), ("--base", "main"), ("--new-branch", "new"),
                            ("--path", "/checkout"), ("--project", "p")):
            with self.subTest(flag=flag):
                self.cli([*self.spawn, "--workspace", "w", flag, value], error="--workspace cannot")
        self.cli(self.spawn, error="requires --base")
        self.cli([*self.spawn, "--isolation", "worktree"], error="requires --base")
        local = [*self.spawn, "--isolation", "local"]
        self.cli(local, error="requires --path")
        for flag in ("--base", "--new-branch"):
            self.cli([*local, "--path", "/checkout", flag, "main"], error="does not accept")
        self.cli(["spawn", "--base", "main"], error="--task or --task-file")
        self.cli([*self.spawn, "--task-file", "-"], error="not both")
        for flag, value in (("--project", ""), ("--path", "  "), ("--new-branch", "  ")):
            self.cli([*self.spawn, "--base", "main", flag, value], error=f"{flag} must not be empty")
        for args in (self.resolve, [*self.spawn, "--base", "main"]):
            self.cli([*args, "--title", "  "], error="must not be empty")
            self.cli([*args, "--title", "🚀" * 31], error="60 UTF-16")
        out = self.cli([*self.resolve, "--title", "🚀" * 30])
        self.assertEqual(out["mcp_create_agent"]["title"], "🚀" * 30)
        _preflight.assert_not_called()
        self.paseo.assert_not_called()


if __name__ == "__main__":
    unittest.main()
