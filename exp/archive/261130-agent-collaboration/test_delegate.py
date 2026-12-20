"""Unit tests for exp/archive/261130-agent-collaboration/delegate.py."""

from __future__ import annotations

import importlib.util
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest
from unittest import mock

_MODULE_PATH = Path(__file__).resolve().parent / "delegate.py"
_SPEC = importlib.util.spec_from_file_location("agent_collab_delegate", _MODULE_PATH)
assert _SPEC is not None and _SPEC.loader is not None
delegate = importlib.util.module_from_spec(_SPEC)
import sys
sys.modules[_SPEC.name] = delegate
_SPEC.loader.exec_module(delegate)


class DelegateWrapperTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="agent-collab-test-"))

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

        # Case-insensitive alias override
        t_gpt = delegate.resolve_target(cfg, role="executor", model_query="GPT")
        self.assertEqual(t_gpt.logical_model, "gpt-6.2-sol")
        self.assertEqual(t_gpt.harness, "codex")
        self.assertEqual(t_gpt.effort, "xhigh")
        self.assertEqual(t_gpt.mode, "auto")

        # Per-host harness + backend model ID override for gemini-4-neon -> opencode
        t_gem_rev = delegate.resolve_target(cfg, role="reviewer", model_query="Neon")
        self.assertEqual(t_gem_rev.logical_model, "gemini-4-neon")
        self.assertEqual(t_gem_rev.harness, "opencode")
        self.assertEqual(t_gem_rev.provider_model_id, "google/gemini-4-neon")
        self.assertEqual(t_gem_rev.mode, "plan")
        self.assertEqual(t_gem_rev.effort, "high")

        t_gem_exec = delegate.resolve_target(cfg, role="executor", model_query="gemini", effort="xhigh")
        self.assertEqual(t_gem_exec.mode, "build")
        self.assertEqual(t_gem_exec.effort, "xhigh")

        # Confirmed default high effort for Claude models
        t_claude = delegate.resolve_target(cfg, role="reviewer", model_query="opus")
        self.assertEqual(t_claude.logical_model, "claude-opus-5-5")
        self.assertEqual(t_claude.harness, "claude")
        self.assertEqual(t_claude.mode, "plan")
        self.assertEqual(t_claude.effort, "high")

    def test_harness_override_requires_matching_provider_model_id(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        with self.assertRaises(delegate.DelegateError) as ctx:
            delegate.resolve_target(cfg, role="reviewer", model_query="astra", harness="opencode")
        self.assertIn("provider-model-id", str(ctx.exception))

        resolved = delegate.resolve_target(
            cfg,
            role="reviewer",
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
            delegate.resolve_target(cfg, role="reviewer", model_query="nonexistent-model")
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

        # File is ALREADY modified (' M') before reviewer starts.
        tracked.write_text("v2\n", encoding="utf-8")
        before = delegate.snapshot_workspace(repo)
        self.assertTrue(delegate.compare_snapshots(before, delegate.snapshot_workspace(repo))["unchanged"])

        # Reviewer sneakily modifies the same already-'M' file again!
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

    def test_send_refuses_reviewer_agent(self):
        with mock.patch.object(
            delegate,
            "_ls_agents",
            return_value=[{"id": "rev-1", "labels": {"role": "reviewer"}}],
        ):
            args = delegate.build_parser().parse_args(["send", "rev-1", "--task", "round 2"])
            with self.assertRaises(delegate.DelegateError) as ctx:
                delegate.cmd_send(args)
            self.assertIn("reviewer", str(ctx.exception))

    def test_build_run_command_rejects_round_above_two(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        target = delegate.resolve_target(cfg, role="reviewer", model_query="astra")
        with self.assertRaises(delegate.DelegateError):
            delegate.build_run_command(
                target,
                host=None,
                title="R3",
                task="check",
                workspace_id="wks_1",
                round_num=3,
            )

    def test_mode_omitted_for_modeless_harness_like_pi(self):
        cfg = delegate.load_config(self.tmp / "missing.toml")
        target = delegate.resolve_target(
            cfg,
            role="reviewer",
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
        self.assertIn("--provider", cmd)
        self.assertIn("pi", cmd)


if __name__ == "__main__":
    unittest.main()
