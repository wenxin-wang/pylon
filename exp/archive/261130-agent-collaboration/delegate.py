#!/usr/bin/env python3
"""Thin Paseo CLI delegation wrapper for agent-collaboration Step 2 trial.

Implements the two-role (executor/reviewer) x configurable-model/alias design in
docs/archive/projects/261130-agent-collaboration/collaboration-design.md using only the
Python standard library and the `paseo` CLI.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import tomllib
from typing import Any


DEFAULT_BOX_SOCKET = Path("/run/box/paseo.sock")
DEFAULT_WAIT_TIMEOUT = "10m"

DEFAULT_ALIASES: dict[str, str] = {
    "gpt": "gpt-6.3-astra",
    "claude": "claude-opus-5-5",
    "gemini": "gemini-4-neon",
    "astra": "gpt-6.3-astra",
    "sol": "gpt-6.2-sol",
    "neon": "gemini-4-neon",
    "opus": "claude-opus-5-5",
    "sonnet": "claude-sonnet-5-5",
}

DEFAULT_MODELS: dict[str, dict[str, Any]] = {
    "gpt-6.3-astra": {
        "harness": "codex",
        "model": "gpt-6.3-astra",
        "effort": "xhigh",
    },
    "gpt-6.2-sol": {
        "harness": "codex",
        "model": "gpt-6.2-sol",
        "effort": "xhigh",
    },
    "gemini-4-neon": {
        "harness": "antigravity",
        "model": "gemini-4-neon",
        "effort": "high",
    },
    "claude-opus-5-5": {
        "harness": "claude",
        "model": "claude-opus-5-5",
        "effort": "high",
    },
    "claude-sonnet-5-5": {
        "harness": "claude",
        "model": "claude-sonnet-5-5",
        "effort": "high",
    },
}

DEFAULT_HARNESSES: dict[str, dict[str, str]] = {
    "codex": {
        "read_mode": "auto",
        "write_mode": "auto",
        "read_guarantee": "soft",
    },
    "antigravity": {
        "read_mode": "plan",
        "write_mode": "accept-edits",
        "read_guarantee": "soft",
    },
    "claude": {
        "read_mode": "plan",
        "write_mode": "acceptEdits",
        "read_guarantee": "plan",
    },
    "opencode": {
        "read_mode": "plan",
        "write_mode": "build",
        "read_guarantee": "plan",
    },
    "pi": {
        "read_mode": "",
        "write_mode": "",
        "read_guarantee": "soft",
    },
}

VALID_ROLES = ("executor", "reviewer")


class DelegateError(RuntimeError):
    """Raised on configuration, validation, or Paseo invocation errors."""


@dataclass(frozen=True)
class ResolvedTarget:
    role: str
    logical_model: str
    harness: str
    provider_model_id: str
    effort: str
    mode: str
    read_guarantee: str


def default_config_path() -> Path:
    xdg = os.environ.get("XDG_CONFIG_HOME", "").strip()
    base = Path(xdg) if xdg else Path.home() / ".config"
    return base / "agent-collaboration" / "models.toml"


def detect_paseo_host(explicit_host: str | None = None, *, box_socket: Path = DEFAULT_BOX_SOCKET) -> str | None:
    if explicit_host:
        return explicit_host
    env_host = os.environ.get("PASEO_HOST", "").strip()
    if env_host:
        return env_host
    if box_socket.exists():
        return f"unix://{box_socket}"
    return None


def _build_ci_map(mapping: dict[str, Any], section: str) -> dict[str, str]:
    ci: dict[str, str] = {}
    for key in mapping:
        lowered = key.lower()
        if lowered in ci and ci[lowered] != key:
            raise DelegateError(
                f"duplicate case-insensitive key in [{section}]: {ci[lowered]!r} vs {key!r}"
            )
        ci[lowered] = key
    return ci


def load_config(config_path: Path | None = None) -> dict[str, Any]:
    """Load shared defaults overlaid with local XDG models.toml if present."""
    aliases = dict(DEFAULT_ALIASES)
    models: dict[str, dict[str, Any]] = {
        name: {**entry, "harnesses": dict(entry.get("harnesses", {}))}
        for name, entry in DEFAULT_MODELS.items()
    }
    harnesses: dict[str, dict[str, str]] = {
        name: dict(entry) for name, entry in DEFAULT_HARNESSES.items()
    }

    path = config_path if config_path is not None else default_config_path()
    if path.exists():
        try:
            raw = tomllib.loads(path.read_text(encoding="utf-8"))
        except (OSError, tomllib.TOMLDecodeError) as exc:
            raise DelegateError(f"failed to read config {path}: {exc}") from exc

        if not isinstance(raw, dict):
            raise DelegateError(f"config {path} must be a TOML table")

        raw_aliases = raw.get("aliases", {})
        if raw_aliases:
            if not isinstance(raw_aliases, dict):
                raise DelegateError("[aliases] must be a table")
            for k, v in raw_aliases.items():
                if not isinstance(k, str) or not isinstance(v, str) or not k.strip() or not v.strip():
                    raise DelegateError(f"invalid alias entry {k!r} = {v!r}")
                aliases[k.strip()] = v.strip()

        raw_models = raw.get("models", {})
        if raw_models:
            if not isinstance(raw_models, dict):
                raise DelegateError("[models] must be a table")
            for name, entry in raw_models.items():
                if not isinstance(entry, dict):
                    raise DelegateError(f"[models.{name!r}] must be a table")
                merged = dict(models.get(name, {}))
                existing_per_h = dict(merged.get("harnesses", {}))
                for field in ("harness", "model", "effort"):
                    if field in entry:
                        val = entry[field]
                        if not isinstance(val, str) or not val.strip():
                            raise DelegateError(f"[models.{name!r}].{field} must be a non-empty string")
                        merged[field] = val.strip()
                if "harnesses" in entry:
                    if not isinstance(entry["harnesses"], dict):
                        raise DelegateError(f"[models.{name!r}.harnesses] must be a table")
                    for h_name, h_cfg in entry["harnesses"].items():
                        if not isinstance(h_cfg, dict):
                            raise DelegateError(f"[models.{name!r}.harnesses.{h_name!r}] must be a table")
                        existing_per_h[h_name] = {**existing_per_h.get(h_name, {}), **h_cfg}
                merged["harnesses"] = existing_per_h
                models[name] = merged

        raw_harnesses = raw.get("harnesses", {})
        if raw_harnesses:
            if not isinstance(raw_harnesses, dict):
                raise DelegateError("[harnesses] must be a table")
            for name, entry in raw_harnesses.items():
                if not isinstance(entry, dict):
                    raise DelegateError(f"[harnesses.{name!r}] must be a table")
                merged_h = dict(harnesses.get(name, {}))
                for field in ("read_mode", "write_mode", "read_guarantee"):
                    if field in entry:
                        val = entry[field]
                        if not isinstance(val, str) or not val.strip():
                            raise DelegateError(f"[harnesses.{name!r}].{field} must be a non-empty string")
                        merged_h[field] = val.strip()
                harnesses[name] = merged_h

    # Validate case-insensitive uniqueness upfront so alias lookup is deterministic.
    _build_ci_map(models, "models")
    _build_ci_map(aliases, "aliases")
    return {
        "config_path": str(path),
        "config_loaded": path.exists(),
        "aliases": aliases,
        "models": models,
        "harnesses": harnesses,
    }


def resolve_target(
    cfg: dict[str, Any],
    *,
    role: str,
    model_query: str,
    effort: str | None = None,
    harness: str | None = None,
    provider_model_id: str | None = None,
    mode: str | None = None,
) -> ResolvedTarget:
    """Resolve role + alias/logical model + overrides in harness-first order."""
    if role not in VALID_ROLES:
        raise DelegateError(f"unsupported role {role!r}; expected one of {', '.join(VALID_ROLES)}")

    query = (model_query or "").strip()
    if not query:
        raise DelegateError("model or alias must be non-empty")

    models: dict[str, dict[str, Any]] = cfg["models"]
    aliases: dict[str, str] = cfg["aliases"]
    harnesses: dict[str, dict[str, str]] = cfg["harnesses"]

    models_ci = _build_ci_map(models, "models")
    aliases_ci = _build_ci_map(aliases, "aliases")

    key = query.lower()
    if key in models_ci:
        logical_model = models_ci[key]
    elif key in aliases_ci:
        target_name = aliases[aliases_ci[key]]
        target_key = target_name.lower()
        if target_key not in models_ci:
            raise DelegateError(
                f"alias {query!r} maps to unknown logical model {target_name!r}; "
                f"available models: {', '.join(sorted(models))}"
            )
        logical_model = models_ci[target_key]
    else:
        raise DelegateError(
            f"unknown model or alias {query!r}; "
            f"models: {', '.join(sorted(models))}; "
            f"aliases: {', '.join(sorted(aliases))}"
        )

    model_cfg = models[logical_model]
    base_harness = model_cfg.get("harness")
    base_model_id = model_cfg.get("model")
    base_effort = model_cfg.get("effort")
    if not base_harness or not base_model_id or not base_effort:
        raise DelegateError(
            f"incomplete model definition for {logical_model!r}: requires harness, model, and effort"
        )

    # Step 1: determine final harness first.
    final_harness = harness.strip() if harness else base_harness

    # Step 2: resolve provider_model_id for the final harness (never silently reuse mismatched IDs).
    per_harness = model_cfg.get("harnesses", {}).get(final_harness, {})
    if provider_model_id:
        final_provider_model_id = provider_model_id.strip()
    elif final_harness == base_harness:
        final_provider_model_id = base_model_id
    elif isinstance(per_harness, dict) and per_harness.get("model"):
        final_provider_model_id = str(per_harness["model"]).strip()
    else:
        raise DelegateError(
            f"harness overridden to {final_harness!r} (configured default is {base_harness!r}) "
            f"for {logical_model!r}, but no --provider-model-id or "
            f"[models.{logical_model!r}.harnesses.{final_harness!r}].model was provided"
        )

    # Step 3: resolve mode from the final harness unless explicitly overridden.
    harness_cfg = harnesses.get(final_harness, {})
    mode_key = "read_mode" if role == "reviewer" else "write_mode"
    if mode is not None:
        final_mode = mode.strip()
    elif mode_key in harness_cfg:
        final_mode = harness_cfg[mode_key]
    else:
        raise DelegateError(
            f"no {mode_key} configured for harness {final_harness!r}; pass --mode or configure [harnesses.{final_harness!r}]"
        )

    read_guarantee = harness_cfg.get("read_guarantee", "unknown")

    # Step 4: resolve effort (explicit override > per-harness > model default).
    if effort:
        final_effort = effort.strip()
    elif isinstance(per_harness, dict) and per_harness.get("effort"):
        final_effort = str(per_harness["effort"]).strip()
    else:
        final_effort = base_effort

    return ResolvedTarget(
        role=role,
        logical_model=logical_model,
        harness=final_harness,
        provider_model_id=final_provider_model_id,
        effort=final_effort,
        mode=final_mode,
        read_guarantee=read_guarantee,
    )


def _run_cmd(args: list[str], *, check: bool = True) -> subprocess.CompletedProcess[str]:
    proc = subprocess.run(args, text=True, capture_output=True)
    if check and proc.returncode != 0:
        detail = (proc.stderr or proc.stdout or "").strip()
        raise DelegateError(f"command failed (exit {proc.returncode}): {' '.join(args)}\n{detail}")
    return proc


def paseo_base_cmd(host: str | None) -> list[str]:
    cmd = ["paseo"]
    if host:
        cmd.extend(["--host", host])
    return cmd


def _parse_json_stdout(proc: subprocess.CompletedProcess[str], label: str) -> Any:
    text = (proc.stdout or "").strip()
    if not text:
        raise DelegateError(f"{label} returned empty stdout (stderr: {(proc.stderr or '').strip()})")
    try:
        return json.loads(text)
    except json.JSONDecodeError as exc:
        raise DelegateError(f"{label} returned non-JSON stdout: {exc}\n{text[:400]}") from exc


def preflight_target(
    target: ResolvedTarget,
    *,
    host: str | None,
    allow_host_provider: bool = False,
) -> dict[str, Any]:
    """Check provider availability, host-privilege boundary, model ID, and thinking option."""
    base = paseo_base_cmd(host)
    providers = _parse_json_stdout(_run_cmd([*base, "provider", "ls", "--json"]), "paseo provider ls")
    if not isinstance(providers, list):
        raise DelegateError("unexpected JSON from paseo provider ls")

    matched = next((p for p in providers if p.get("provider") == target.harness), None)
    if matched is None:
        available = [p.get("provider") for p in providers if p.get("status") == "available"]
        raise DelegateError(
            f"provider {target.harness!r} not found in Paseo; available: {', '.join(map(str, available))}"
        )
    if matched.get("status") != "available":
        raise DelegateError(
            f"provider {target.harness!r} is not available (status={matched.get('status')!r})"
        )

    is_box_daemon = host == f"unix://{DEFAULT_BOX_SOCKET}"
    label = str(matched.get("label") or "")
    is_host_provider = target.harness.endswith("-host") or label.startswith("宿主")
    if not is_box_daemon and is_host_provider and not allow_host_provider:
        raise DelegateError(
            f"provider {target.harness!r} ({label}) is host-privileged; "
            f"pass --allow-host-provider only with explicit human approval"
        )

    models = _parse_json_stdout(
        _run_cmd([*base, "provider", "models", target.harness, "--thinking", "--json"]),
        f"paseo provider models {target.harness}",
    )
    if not isinstance(models, list):
        raise DelegateError("unexpected JSON from paseo provider models")

    model_info = next((m for m in models if m.get("id") == target.provider_model_id), None)
    if model_info is None:
        known = [m.get("id") for m in models[:12]]
        raise DelegateError(
            f"model {target.provider_model_id!r} not found under provider {target.harness!r}; "
            f"sample available IDs: {', '.join(map(str, known))}"
        )

    thinking_ids = model_info.get("thinkingOptionIds") or []
    if thinking_ids and target.effort not in thinking_ids:
        raise DelegateError(
            f"effort {target.effort!r} is not supported by {target.harness}/{target.provider_model_id}; "
            f"supported: {', '.join(thinking_ids)}"
        )

    return {
        "provider_label": label,
        "is_host_provider": is_host_provider,
        "supported_thinking": thinking_ids,
    }


def _sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _hash_path_state(root: Path, rel_path: str) -> str:
    full = root / rel_path
    if full.is_symlink():
        return f"symlink:{os.readlink(full)}"
    if not full.exists():
        return "missing"
    if full.is_dir():
        return "dir"
    return f"file:{_sha256_bytes(full.read_bytes())}"


def snapshot_workspace(cwd: Path) -> dict[str, Any]:
    """Capture git HEAD, diffs, and working-tree content hashes for read-only verification."""
    root = Path(cwd).expanduser().resolve()
    head = _run_cmd(["git", "-C", str(root), "rev-parse", "HEAD"]).stdout.strip()
    diff_unstaged = subprocess.run(
        ["git", "-C", str(root), "diff", "--binary"], capture_output=True, check=True
    ).stdout
    diff_staged = subprocess.run(
        ["git", "-C", str(root), "diff", "--cached", "--binary"], capture_output=True, check=True
    ).stdout
    status_proc = subprocess.run(
        ["git", "-C", str(root), "status", "--porcelain=v1", "-z", "-uall"],
        capture_output=True,
        check=True,
    )
    entries = status_proc.stdout.split(b"\x00")
    status_map: dict[str, str] = {}
    file_hashes: dict[str, str] = {}
    idx = 0
    while idx < len(entries):
        entry = entries[idx]
        idx += 1
        if not entry:
            continue
        code = entry[:2].decode("utf-8", errors="replace")
        rel = entry[3:].decode("utf-8", errors="surrogateescape")
        status_map[rel] = code
        file_hashes[rel] = _hash_path_state(root, rel)
        # Rename/copy entries are followed by an extra NUL-terminated original path.
        if code[0] in ("R", "C") or code[1] in ("R", "C"):
            if idx < len(entries):
                orig = entries[idx].decode("utf-8", errors="surrogateescape")
                idx += 1
                file_hashes.setdefault(orig, _hash_path_state(root, orig))

    return {
        "cwd": str(root),
        "head": head,
        "diff_sha256": _sha256_bytes(diff_unstaged),
        "cached_diff_sha256": _sha256_bytes(diff_staged),
        "status": status_map,
        "file_hashes": file_hashes,
    }


def compare_snapshots(before: dict[str, Any], after: dict[str, Any]) -> dict[str, Any]:
    """Compare two workspace content snapshots, catching edits even to already-modified files."""
    head_changed = before["head"] != after["head"]
    diff_changed = before["diff_sha256"] != after["diff_sha256"]
    cached_diff_changed = before["cached_diff_sha256"] != after["cached_diff_sha256"]

    all_paths = sorted(set(before["file_hashes"]) | set(after["file_hashes"]))
    changed_paths = [
        p
        for p in all_paths
        if before["file_hashes"].get(p) != after["file_hashes"].get(p)
        or before["status"].get(p) != after["status"].get(p)
    ]
    unchanged = not (head_changed or diff_changed or cached_diff_changed or changed_paths)
    return {
        "unchanged": unchanged,
        "head_changed": head_changed,
        "diff_changed": diff_changed,
        "cached_diff_changed": cached_diff_changed,
        "changed_paths": changed_paths,
    }


def extract_turn_reply(logs_payload: dict[str, Any], *, after_index: int = 0) -> dict[str, Any]:
    """Extract current-turn assistant_message texts from `paseo logs --json`."""
    items = logs_payload.get("items") or []
    if not isinstance(items, list):
        raise DelegateError("unexpected logs JSON: 'items' is not a list")

    turn_items = items[after_index:]
    # If there is a user_message boundary inside the slice, take only messages after the last one.
    last_user_idx = -1
    for i, item in enumerate(turn_items):
        if isinstance(item, dict) and item.get("type") == "user_message":
            last_user_idx = i
    if last_user_idx >= 0:
        turn_items = turn_items[last_user_idx + 1 :]

    assistant_texts = [
        str(item.get("text") or "").strip()
        for item in turn_items
        if isinstance(item, dict)
        and item.get("type") == "assistant_message"
        and str(item.get("text") or "").strip()
    ]
    errors = [
        item
        for item in turn_items
        if isinstance(item, dict) and item.get("type") == "error"
    ]
    return {
        "total_log_items": len(items),
        "turn_assistant_count": len(assistant_texts),
        "final_reply": assistant_texts[-1] if assistant_texts else "",
        "assistant_messages": assistant_texts,
        "turn_errors": errors,
    }


def _extract_agent_id(payload: Any) -> str | None:
    if isinstance(payload, dict):
        for key in ("id", "Id", "agentId", "AgentId"):
            val = payload.get(key)
            if isinstance(val, str) and val.strip():
                return val.strip()
        nested = payload.get("agent")
        if isinstance(nested, dict):
            return _extract_agent_id(nested)
    elif isinstance(payload, list) and len(payload) == 1:
        return _extract_agent_id(payload[0])
    return None


def _ls_agents(host: str | None) -> list[dict[str, Any]]:
    data = _parse_json_stdout(
        _run_cmd([*paseo_base_cmd(host), "ls", "-g", "-a", "--json"]), "paseo ls"
    )
    if not isinstance(data, list):
        raise DelegateError("unexpected JSON from paseo ls")
    return data


def _find_agent_in_ls(agents: list[dict[str, Any]], agent_id: str) -> dict[str, Any] | None:
    for item in agents:
        iid = str(item.get("id") or "")
        if iid == agent_id or iid.startswith(agent_id):
            return item
    return None


def _resolve_workspace_cwd(host: str | None, workspace_id: str) -> Path | None:
    for item in _ls_agents(host):
        if item.get("workspaceId") == workspace_id and item.get("cwd"):
            return Path(str(item["cwd"])).expanduser().resolve()
    return None


def _inspect_agent(host: str | None, agent_id: str) -> dict[str, Any]:
    data = _parse_json_stdout(
        _run_cmd([*paseo_base_cmd(host), "inspect", agent_id, "--json"]), "paseo inspect"
    )
    if not isinstance(data, dict):
        raise DelegateError("unexpected JSON from paseo inspect")
    return data


def _logs_agent(host: str | None, agent_id: str) -> dict[str, Any]:
    data = _parse_json_stdout(
        _run_cmd([*paseo_base_cmd(host), "logs", agent_id, "--json"]), "paseo logs"
    )
    if not isinstance(data, dict):
        raise DelegateError("unexpected JSON from paseo logs")
    return data


def _read_task_text(task: str | None, task_file: str | None) -> str:
    if task is not None and task_file is not None:
        raise DelegateError("specify either --task or --task-file, not both")
    if task_file is not None:
        if task_file == "-":
            text = sys.stdin.read()
        else:
            text = Path(task_file).read_text(encoding="utf-8")
    elif task is not None:
        text = task
    else:
        raise DelegateError("either --task or --task-file is required")
    if not text.strip():
        raise DelegateError("task prompt must be non-empty")
    return text


def build_run_command(
    target: ResolvedTarget,
    *,
    host: str | None,
    title: str,
    task: str,
    base_ref: str | None = None,
    new_branch: str | None = None,
    workspace_id: str | None = None,
    round_num: int | None = None,
    wait_timeout: str | None = DEFAULT_WAIT_TIMEOUT,
    no_wait: bool = False,
) -> list[str]:
    cmd = [*paseo_base_cmd(host), "run", "--json"]
    cmd.extend(["--provider", target.harness])
    cmd.extend(["--model", target.provider_model_id])
    cmd.extend(["--thinking", target.effort])
    if target.mode:
        cmd.extend(["--mode", target.mode])
    cmd.extend(["--title", title])
    cmd.extend(["--label", f"role={target.role}"])
    cmd.extend(["--label", f"model={target.logical_model}"])

    if target.role == "executor":
        if not base_ref:
            raise DelegateError("executor requires --base (e.g. refs/remotes/origin/main or refs/heads/<branch>)")
        cmd.extend(["--new-workspace", "worktree", "--worktree-mode", "branch-off", "--base", base_ref])
        if new_branch:
            cmd.extend(["--new-branch", new_branch])
    else:
        if round_num is not None:
            if round_num not in (1, 2):
                raise DelegateError(f"reviewer --round must be 1 or 2 (max 2 rounds), got {round_num}")
            cmd.extend(["--label", f"round={round_num}"])
        if workspace_id:
            cmd.extend(["--workspace", workspace_id])

    if no_wait:
        cmd.append("--no-wait")
    elif wait_timeout:
        cmd.extend(["--wait-timeout", wait_timeout])

    cmd.append(task)
    return cmd


def _collect_agent_result(
    host: str | None,
    agent_id: str,
    *,
    after_index: int = 0,
    expected_cwd: Path | None = None,
    before_snapshot: dict[str, Any] | None = None,
    run_exit_code: int = 0,
    run_payload: Any = None,
    elapsed_seconds: float | None = None,
) -> dict[str, Any]:
    inspected = _inspect_agent(host, agent_id)
    ls_entry = _find_agent_in_ls(_ls_agents(host), agent_id) or {}
    logs = _logs_agent(host, agent_id)
    reply_info = extract_turn_reply(logs, after_index=after_index)

    status = str(inspected.get("Status") or "")
    pending_perms = inspected.get("PendingPermissions") or []
    actual_cwd_raw = inspected.get("Cwd")
    actual_cwd = Path(actual_cwd_raw).expanduser().resolve() if actual_cwd_raw else None

    cwd_matches: bool | None = None
    if expected_cwd is not None and actual_cwd is not None:
        cwd_matches = actual_cwd == expected_cwd.expanduser().resolve()

    readonly_check: dict[str, Any] | None = None
    if before_snapshot is not None:
        snap_cwd = actual_cwd or expected_cwd
        if snap_cwd is not None and snap_cwd.exists():
            after_snapshot = snapshot_workspace(snap_cwd)
            readonly_check = compare_snapshots(before_snapshot, after_snapshot)

    run_status = ""
    if isinstance(run_payload, dict):
        run_status = str(run_payload.get("status") or run_payload.get("Status") or "")

    completed_normally = (
        run_exit_code == 0
        and run_status.lower() not in ("timeout", "error")
        and status in ("idle", "closed")
        and not pending_perms
        and not reply_info["turn_errors"]
        and bool(reply_info["final_reply"])
        and (cwd_matches is not False)
    )

    return {
        "agent_id": inspected.get("Id") or agent_id,
        "workspace_id": ls_entry.get("workspaceId"),
        "status": status,
        "run_exit_code": run_exit_code,
        "run_status": run_status or None,
        "completed_normally": completed_normally,
        "elapsed_seconds": round(elapsed_seconds, 2) if elapsed_seconds is not None else None,
        "provider": inspected.get("Provider"),
        "model": inspected.get("Model"),
        "thinking": inspected.get("Thinking"),
        "mode": inspected.get("Mode"),
        "cwd": str(actual_cwd) if actual_cwd else actual_cwd_raw,
        "expected_cwd": str(expected_cwd.expanduser().resolve()) if expected_cwd else None,
        "cwd_matches": cwd_matches,
        "pending_permissions": pending_perms,
        "last_usage": inspected.get("LastUsage"),
        "parent_agent_id": inspected.get("ParentAgentId"),
        "readonly_check": readonly_check,
        **reply_info,
    }


def cmd_resolve(args: argparse.Namespace) -> int:
    cfg = load_config(Path(args.config) if args.config else None)
    host = detect_paseo_host(args.host)
    target = resolve_target(
        cfg,
        role=args.role,
        model_query=args.model,
        effort=args.effort,
        harness=args.harness,
        provider_model_id=args.provider_model_id,
        mode=args.mode,
    )
    preflight = None
    if not args.no_preflight:
        preflight = preflight_target(target, host=host, allow_host_provider=args.allow_host_provider)

    preview_cmd = build_run_command(
        target,
        host=host,
        title=args.title or f"{target.role}: <title>",
        task="<delegation brief>",
        base_ref=args.base or ("refs/remotes/origin/main" if target.role == "executor" else None),
        new_branch=args.new_branch,
        workspace_id=args.workspace,
        round_num=args.round,
        wait_timeout=args.wait_timeout,
        no_wait=args.no_wait,
    )
    output = {
        "config_path": cfg["config_path"],
        "config_loaded": cfg["config_loaded"],
        "host": host,
        "target": target.__dict__,
        "preflight": preflight,
        "command_preview": preview_cmd,
    }
    print(json.dumps(output, ensure_ascii=False, indent=2))
    return 0


def cmd_run(args: argparse.Namespace) -> int:
    cfg = load_config(Path(args.config) if args.config else None)
    host = detect_paseo_host(args.host)
    task = _read_task_text(args.task, args.task_file)
    target = resolve_target(
        cfg,
        role=args.role,
        model_query=args.model,
        effort=args.effort,
        harness=args.harness,
        provider_model_id=args.provider_model_id,
        mode=args.mode,
    )
    if not args.no_preflight:
        preflight_target(target, host=host, allow_host_provider=args.allow_host_provider)

    expected_cwd: Path | None = None
    before_snapshot: dict[str, Any] | None = None
    if target.role == "reviewer":
        if not args.workspace and not args.current_workspace:
            raise DelegateError(
                "reviewer requires --workspace <workspace_id> (or --current-workspace for the caller workspace)"
            )
        if args.cwd:
            expected_cwd = Path(args.cwd).expanduser().resolve()
        elif args.workspace:
            expected_cwd = _resolve_workspace_cwd(host, args.workspace)
            if expected_cwd is None:
                raise DelegateError(
                    f"could not determine cwd for workspace {args.workspace!r} from paseo ls; pass --cwd explicitly"
                )
        else:
            expected_cwd = Path.cwd().resolve()
        before_snapshot = snapshot_workspace(expected_cwd)

    title = args.title
    if not title:
        if target.role == "reviewer" and args.round:
            title = f"reviewer R{args.round}: {target.logical_model}"
        else:
            title = f"{target.role}: {target.logical_model}"

    cmd = build_run_command(
        target,
        host=host,
        title=title,
        task=task,
        base_ref=args.base,
        new_branch=args.new_branch,
        workspace_id=args.workspace,
        round_num=args.round,
        wait_timeout=args.wait_timeout,
        no_wait=args.no_wait,
    )

    started = time.monotonic()
    proc = subprocess.run(cmd, text=True, capture_output=True)
    elapsed = time.monotonic() - started

    run_payload: Any = None
    stdout_text = (proc.stdout or "").strip()
    if stdout_text:
        try:
            run_payload = json.loads(stdout_text)
        except json.JSONDecodeError:
            run_payload = {"raw_stdout": stdout_text}

    agent_id = _extract_agent_id(run_payload)
    if not agent_id:
        detail = (proc.stderr or proc.stdout or "").strip()
        raise DelegateError(f"paseo run did not return an agent id (exit {proc.returncode}): {detail}")

    if args.no_wait:
        ls_entry = _find_agent_in_ls(_ls_agents(host), agent_id) or {}
        print(
            json.dumps(
                {
                    "agent_id": agent_id,
                    "workspace_id": ls_entry.get("workspaceId"),
                    "target": target.__dict__,
                    "expected_cwd": str(expected_cwd) if expected_cwd else None,
                    "before_snapshot": before_snapshot,
                    "run_payload": run_payload,
                },
                ensure_ascii=False,
                indent=2,
            )
        )
        return 0

    result = _collect_agent_result(
        host,
        agent_id,
        after_index=0,
        expected_cwd=expected_cwd,
        before_snapshot=before_snapshot,
        run_exit_code=proc.returncode,
        run_payload=run_payload,
        elapsed_seconds=elapsed,
    )
    result["target"] = target.__dict__
    print(json.dumps(result, ensure_ascii=False, indent=2))
    if not result["completed_normally"]:
        return 2
    if result["readonly_check"] and not result["readonly_check"]["unchanged"]:
        return 3
    return 0


def cmd_send(args: argparse.Namespace) -> int:
    host = detect_paseo_host(args.host)
    task = _read_task_text(args.task, args.task_file)

    ls_entry = _find_agent_in_ls(_ls_agents(host), args.agent_id)
    if ls_entry is not None:
        role_label = (ls_entry.get("labels") or {}).get("role")
        if role_label == "reviewer":
            raise DelegateError(
                f"refusing to send follow-up to reviewer agent {args.agent_id!r}; "
                f"start a new reviewer instance for each review round"
            )

    before_logs = _logs_agent(host, args.agent_id)
    before_count = len(before_logs.get("items") or [])

    with tempfile.NamedTemporaryFile("w", encoding="utf-8", suffix=".md", delete=False) as tf:
        tf.write(task)
        prompt_file = Path(tf.name)

    try:
        cmd = [*paseo_base_cmd(host), "send", "--json", "--prompt-file", str(prompt_file)]
        if args.no_wait:
            cmd.append("--no-wait")
        cmd.append(args.agent_id)

        started = time.monotonic()
        proc = subprocess.run(cmd, text=True, capture_output=True)
        elapsed = time.monotonic() - started
    finally:
        prompt_file.unlink(missing_ok=True)

    send_payload: Any = None
    if (proc.stdout or "").strip():
        try:
            send_payload = json.loads(proc.stdout)
        except json.JSONDecodeError:
            send_payload = {"raw_stdout": proc.stdout.strip()}

    if args.no_wait:
        print(
            json.dumps(
                {
                    "agent_id": args.agent_id,
                    "before_item_count": before_count,
                    "send_exit_code": proc.returncode,
                    "send_payload": send_payload,
                },
                ensure_ascii=False,
                indent=2,
            )
        )
        return 0 if proc.returncode == 0 else 2

    result = _collect_agent_result(
        host,
        args.agent_id,
        after_index=before_count,
        run_exit_code=proc.returncode,
        run_payload=send_payload,
        elapsed_seconds=elapsed,
    )
    print(json.dumps(result, ensure_ascii=False, indent=2))
    return 0 if result["completed_normally"] else 2


def cmd_collect(args: argparse.Namespace) -> int:
    host = detect_paseo_host(args.host)
    started = time.monotonic()
    wait_exit = 0
    wait_payload: Any = None
    if args.wait:
        cmd = [*paseo_base_cmd(host), "wait", "--json"]
        if args.wait_timeout_seconds is not None:
            cmd.extend(["--timeout", str(args.wait_timeout_seconds)])
        cmd.append(args.agent_id)
        proc = subprocess.run(cmd, text=True, capture_output=True)
        wait_exit = proc.returncode
        if (proc.stdout or "").strip():
            try:
                wait_payload = json.loads(proc.stdout)
            except json.JSONDecodeError:
                wait_payload = {"raw_stdout": proc.stdout.strip()}
    elapsed = time.monotonic() - started if args.wait else None

    expected_cwd = Path(args.cwd).expanduser().resolve() if args.cwd else None
    result = _collect_agent_result(
        host,
        args.agent_id,
        after_index=args.after_index,
        expected_cwd=expected_cwd,
        run_exit_code=wait_exit,
        run_payload=wait_payload,
        elapsed_seconds=elapsed,
    )
    print(json.dumps(result, ensure_ascii=False, indent=2))
    return 0 if result["completed_normally"] else 2


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="delegate.py",
        description="Thin Paseo CLI delegation wrapper for executor/reviewer roles.",
    )
    sub = parser.add_subparsers(dest="subcommand", required=True)

    def add_common_target_args(p: argparse.ArgumentParser) -> None:
        p.add_argument("--role", required=True, choices=VALID_ROLES)
        p.add_argument("--model", required=True, help="Logical model name or alias (e.g. gpt, astra, opus)")
        p.add_argument("--effort", help="Override thinking effort (--thinking)")
        p.add_argument("--harness", help="Override Paseo provider/harness")
        p.add_argument("--provider-model-id", help="Override backend model ID for the final harness")
        p.add_argument("--mode", help="Override Paseo --mode")
        p.add_argument("--config", help="Override models.toml path")
        p.add_argument("--host", help="Explicit Paseo --host endpoint")
        p.add_argument("--allow-host-provider", action="store_true", help="Allow host-privileged providers")
        p.add_argument("--no-preflight", action="store_true", help="Skip Paseo provider/model preflight check")
        p.add_argument("--title", help="Agent title")
        p.add_argument("--base", help="Base ref for executor worktree (e.g. refs/remotes/origin/main)")
        p.add_argument("--new-branch", help="Optional new branch name for executor worktree")
        p.add_argument("--workspace", help="Target workspace ID for reviewer")
        p.add_argument("--round", type=int, help="Review round number (1 or 2)")
        p.add_argument("--wait-timeout", default=DEFAULT_WAIT_TIMEOUT, help="Wait timeout (default: 10m)")
        p.add_argument("--no-wait", action="store_true", help="Return immediately after launching agent")

    p_resolve = sub.add_parser("resolve", help="Resolve alias/model/harness/mode/effort and preview command")
    add_common_target_args(p_resolve)
    p_resolve.set_defaults(func=cmd_resolve)

    p_run = sub.add_parser("run", help="Launch an executor or reviewer agent and collect structured output")
    add_common_target_args(p_run)
    p_run.add_argument("--task", help="Inline delegation brief")
    p_run.add_argument("--task-file", help="Path to UTF-8 delegation brief file, or '-' for stdin")
    p_run.add_argument("--cwd", help="Expected target cwd for reviewer verification and read-only snapshot")
    p_run.add_argument(
        "--current-workspace",
        action="store_true",
        help="Allow reviewer to inspect the caller workspace without --workspace",
    )
    p_run.set_defaults(func=cmd_run)

    p_send = sub.add_parser("send", help="Send follow-up instructions to an existing executor agent")
    p_send.add_argument("agent_id", help="Existing executor agent ID")
    p_send.add_argument("--task", help="Inline follow-up message")
    p_send.add_argument("--task-file", help="Path to UTF-8 follow-up message file, or '-' for stdin")
    p_send.add_argument("--host", help="Explicit Paseo --host endpoint")
    p_send.add_argument("--no-wait", action="store_true", help="Return immediately without waiting")
    p_send.set_defaults(func=cmd_send)

    p_collect = sub.add_parser("collect", help="Wait (optional), inspect, and extract reply for an agent")
    p_collect.add_argument("agent_id", help="Agent ID")
    p_collect.add_argument("--host", help="Explicit Paseo --host endpoint")
    p_collect.add_argument("--wait", action="store_true", help="Call paseo wait before inspecting")
    p_collect.add_argument("--wait-timeout-seconds", type=int, help="Optional timeout in seconds for paseo wait")
    p_collect.add_argument("--after-index", type=int, default=0, help="Log item index boundary for current turn")
    p_collect.add_argument("--cwd", help="Expected cwd to check against inspected Cwd")
    p_collect.set_defaults(func=cmd_collect)

    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        return args.func(args)
    except DelegateError as exc:
        print(f"delegate.py error: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
