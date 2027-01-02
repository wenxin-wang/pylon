#!/usr/bin/env python3
"""Paseo MCP/CLI delegation helper for the agent-collaboration global skill.

Supports delegation (exec / search / review) and independent sessions (spawn), per-host configurable
model aliases/defaults/harness mappings in
$XDG_CONFIG_HOME/agent-collaboration/models.toml, MCP parameter resolution,
cross-worktree Cwd verification, structured assistant_message extraction, and
before/after workspace content snapshots for non-mutating search and review
tasks.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass
import hashlib
import json
import os
from pathlib import Path
import re
import secrets
import subprocess
import sys
import tempfile
import time
import tomllib
from typing import Any


DEFAULT_BOX_SOCKET = Path("/run/box/paseo.sock")
DEFAULT_WAIT_TIMEOUT = "10m"
PREFLIGHT_RETRY_DELAYS: tuple[float, ...] = (0.5, 1.0, 1.5, 2.0)
REVIEW_TIERS = ("routine", "high-risk")
KNOWN_TEXT_ONLY_BACKEND_MODELS: frozenset[str] = frozenset({"deepseek/deepseek-v4-pro"})
_RUN_ID_RE = re.compile(r"^[A-Za-z0-9_-]{1,64}$")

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

DEFAULT_KIND_MODELS: dict[str, list[str]] = {
    "exec": ["gpt-6.3-astra", "claude-opus-5-5"],
    "spawn": ["gemini-4-neon", "claude-opus-5-5", "gpt-6.3-astra"],
    "review": ["claude-opus-5-5", "gpt-6.3-astra"],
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
        "box_read_mode": "full-access",
        "write_mode": "full-access",
        "read_guarantee": "soft",
    },
    "antigravity": {
        "read_mode": "plan",
        "box_read_mode": "full-access",
        "write_mode": "full-access",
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
        "read_guarantee": "soft",
    },
    "pi": {
        "read_mode": "",
        "write_mode": "",
        "read_guarantee": "soft",
    },
}

DELEGATION_KINDS = ("exec", "search", "review")
VALID_KINDS = (*DELEGATION_KINDS, "spawn")
NON_MUTATING_KINDS = ("search", "review")


class DelegateError(RuntimeError):
    """Raised on configuration, validation, or Paseo invocation errors."""


@dataclass(frozen=True)
class ResolvedTarget:
    kind: str
    logical_model: str
    harness: str
    provider_model_id: str
    effort: str
    mode: str
    read_guarantee: str
    vision: bool | None = None


def default_config_path() -> Path:
    xdg = os.environ.get("XDG_CONFIG_HOME", "").strip()
    base = Path(xdg) if xdg else Path.home() / ".config"
    return base / "agent-collaboration" / "models.toml"


def default_state_runs_dir() -> Path:
    xdg = os.environ.get("XDG_STATE_HOME", "").strip()
    base = Path(xdg) if xdg else Path.home() / ".local" / "state"
    return base / "agent-collaboration" / "runs"


def _is_box_daemon(host: str | None) -> bool:
    return host == f"unix://{DEFAULT_BOX_SOCKET}"


def detect_paseo_host(
    explicit_host: str | None = None, *, box_socket: Path = DEFAULT_BOX_SOCKET
) -> str | None:
    if explicit_host:
        return explicit_host
    env_host = os.environ.get("PASEO_HOST", "").strip()
    if env_host:
        return env_host
    if box_socket.exists():
        return f"unix://{box_socket}"
    return None


def infer_model_family(name: str | None) -> str | None:
    """Normalize a model name or family alias into a comparable family identifier."""
    if not name:
        return None
    low = name.strip().lower()
    if not low:
        return None
    if any(tok in low for tok in ("openai", "gpt", "codex", "astra", "sol", "terra")):
        return "openai"
    if any(tok in low for tok in ("anthropic", "claude", "opus", "sonnet", "haiku", "fable")):
        return "anthropic"
    if any(tok in low for tok in ("google", "gemini", "neon")):
        return "google"
    return low.split("/", 1)[-1].split("-", 1)[0]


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


def _parse_default_list(kind: str, value: Any) -> list[str] | list[list[str]]:
    if isinstance(value, str):
        item = value.strip()
        if not item:
            raise DelegateError(f"[defaults].{kind} must be a non-empty string or list of strings")
        return [item]
    if isinstance(value, list) and value:
        if all(isinstance(x, str) and x.strip() for x in value):
            return [x.strip() for x in value]
        if all(
            isinstance(slot, list) and slot and all(isinstance(x, str) and x.strip() for x in slot)
            for slot in value
        ):
            if kind == "spawn" or (kind not in NON_MUTATING_KINDS and len(value) > 1):
                raise DelegateError(
                    f"[defaults].{kind} does not support parallel fan-out slots; "
                    f"only non-mutating kinds ({', '.join(NON_MUTATING_KINDS)}) support nested slot lists"
                )
            slots = [[x.strip() for x in slot] for slot in value]
            return slots[0] if len(slots) == 1 else slots
    raise DelegateError(
        f"[defaults].{kind} must be a non-empty string, a list of non-empty strings, "
        f"or (for search/review) a list of non-empty fallback lists"
    )


def _normalize_default_slots(raw: Any) -> list[list[str]]:
    if not raw:
        return []
    if isinstance(raw, list) and all(isinstance(x, str) for x in raw):
        return [list(raw)]
    if isinstance(raw, list) and all(isinstance(x, list) for x in raw):
        return [list(slot) for slot in raw]
    raise DelegateError(f"invalid normalized default slots: {raw!r}")


def _flatten_default_slots(raw: list[str] | list[list[str]]) -> list[str]:
    slots = _normalize_default_slots(raw)
    flat: list[str] = []
    seen: set[str] = set()
    for slot in slots:
        for item in slot:
            if item not in seen:
                seen.add(item)
                flat.append(item)
    return flat


def load_config(
    config_path: Path | None = None, *, require_exists: bool = False
) -> dict[str, Any]:
    """Load shared defaults overlaid with local XDG models.toml if present."""
    aliases = dict(DEFAULT_ALIASES)
    defaults: dict[str, list[str] | list[list[str]]] = {
        k: list(v) for k, v in DEFAULT_KIND_MODELS.items()
    }
    models: dict[str, dict[str, Any]] = {
        name: {**entry, "harnesses": dict(entry.get("harnesses", {}))}
        for name, entry in DEFAULT_MODELS.items()
    }
    harnesses: dict[str, dict[str, str]] = {
        name: dict(entry) for name, entry in DEFAULT_HARNESSES.items()
    }

    path = (config_path if config_path is not None else default_config_path()).expanduser()
    if require_exists and not path.exists():
        raise DelegateError(f"explicit config file not found: {path}")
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

        raw_defaults = raw.get("defaults", {})
        if raw_defaults:
            if not isinstance(raw_defaults, dict):
                raise DelegateError("[defaults] must be a table")
            for kind_name, val in raw_defaults.items():
                if kind_name not in VALID_KINDS:
                    raise DelegateError(
                        f"unknown task kind {kind_name!r} in [defaults]; expected {', '.join(VALID_KINDS)}"
                    )
                defaults[kind_name] = _parse_default_list(kind_name, val)

        raw_models = raw.get("models", {})
        if raw_models:
            if not isinstance(raw_models, dict):
                raise DelegateError("[models] must be a table")
            for name, entry in raw_models.items():
                if not isinstance(entry, dict):
                    raise DelegateError(f"[models.{name!r}] must be a table")
                merged = dict(models.get(name, {}))
                existing_per_h = dict(merged.get("harnesses", {}))
                for field in ("harness", "model"):
                    if field in entry:
                        val = entry[field]
                        if not isinstance(val, str) or not val.strip():
                            raise DelegateError(
                                f"[models.{name!r}].{field} must be a non-empty string"
                            )
                        merged[field] = val.strip()
                if "effort" in entry:
                    val = entry["effort"]
                    if not isinstance(val, str):
                        raise DelegateError(f"[models.{name!r}].effort must be a string")
                    merged["effort"] = val.strip()
                if "vision" in entry:
                    val = entry["vision"]
                    if not isinstance(val, bool):
                        raise DelegateError(f"[models.{name!r}].vision must be a boolean")
                    merged["vision"] = val
                if "harnesses" in entry:
                    if not isinstance(entry["harnesses"], dict):
                        raise DelegateError(f"[models.{name!r}.harnesses] must be a table")
                    for h_name, h_cfg in entry["harnesses"].items():
                        if not isinstance(h_cfg, dict):
                            raise DelegateError(
                                f"[models.{name!r}.harnesses.{h_name!r}] must be a table"
                            )
                        if "vision" in h_cfg and not isinstance(h_cfg["vision"], bool):
                            raise DelegateError(
                                f"[models.{name!r}.harnesses.{h_name!r}].vision must be a boolean"
                            )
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
                for field in ("read_mode", "box_read_mode", "write_mode", "read_guarantee"):
                    if field in entry:
                        val = entry[field]
                        if not isinstance(val, str):
                            raise DelegateError(f"[harnesses.{name!r}].{field} must be a string")
                        merged_h[field] = val.strip()
                if "read_mode" in entry and "box_read_mode" not in entry:
                    merged_h.pop("box_read_mode", None)
                harnesses[name] = merged_h

    if "search" not in defaults:
        defaults["search"] = _flatten_default_slots(defaults["review"])

    _build_ci_map(models, "models")
    _build_ci_map(aliases, "aliases")
    return {
        "config_path": str(path),
        "config_loaded": path.exists(),
        "aliases": aliases,
        "defaults": defaults,
        "models": models,
        "harnesses": harnesses,
    }


def resolve_target(
    cfg: dict[str, Any],
    *,
    kind: str,
    model_query: str,
    effort: str | None = None,
    harness: str | None = None,
    provider_model_id: str | None = None,
    mode: str | None = None,
    host: str | None = None,
) -> ResolvedTarget:
    """Resolve task kind + alias/logical model + overrides in harness-first order."""
    if kind not in VALID_KINDS:
        raise DelegateError(f"unsupported task kind {kind!r}; expected one of {', '.join(VALID_KINDS)}")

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
    base_effort = str(model_cfg.get("effort") or "").strip()
    if not base_harness or not base_model_id:
        raise DelegateError(
            f"incomplete model definition for {logical_model!r}: requires harness and model"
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
    mode_key = "read_mode" if kind in NON_MUTATING_KINDS else "write_mode"
    if mode is not None:
        final_mode = mode.strip()
    elif (
        kind in NON_MUTATING_KINDS
        and _is_box_daemon(host)
        and "box_read_mode" in harness_cfg
    ):
        final_mode = harness_cfg["box_read_mode"]
    elif mode_key in harness_cfg:
        final_mode = harness_cfg[mode_key]
    else:
        raise DelegateError(
            f"no {mode_key} configured for harness {final_harness!r}; pass --mode or configure [harnesses.{final_harness!r}]"
        )

    configured_guarantee = harness_cfg.get("read_guarantee", "soft")
    configured_read_mode = harness_cfg.get("read_mode")
    if (
        configured_guarantee == "plan"
        and configured_read_mode
        and final_mode == configured_read_mode
    ):
        read_guarantee = "plan"
    else:
        read_guarantee = "soft"

    # Step 4: resolve effort (explicit override > per-harness > model default; empty = omit).
    if effort is not None:
        final_effort = effort.strip()
    elif isinstance(per_harness, dict) and "effort" in per_harness:
        per_h_effort = per_harness["effort"]
        if not isinstance(per_h_effort, str):
            raise DelegateError(
                f"[models.{logical_model!r}.harnesses.{final_harness!r}].effort must be a string"
            )
        final_effort = per_h_effort.strip()
    else:
        final_effort = base_effort

    # Step 5: resolve explicit vision flag (per-harness > model default > None/auto).
    if isinstance(per_harness, dict) and "vision" in per_harness:
        final_vision: bool | None = bool(per_harness["vision"])
    elif "vision" in model_cfg:
        final_vision = bool(model_cfg["vision"])
    else:
        final_vision = None

    return ResolvedTarget(
        kind=kind,
        logical_model=logical_model,
        harness=final_harness,
        provider_model_id=final_provider_model_id,
        effort=final_effort,
        mode=final_mode,
        read_guarantee=read_guarantee,
        vision=final_vision,
    )


def _target_supports_vision(
    target: ResolvedTarget, preflight: dict[str, Any] | None = None
) -> bool:
    if target.vision is True:
        return True
    if target.vision is False:
        return False
    if isinstance(preflight, dict) and preflight.get("vision_supported") is False:
        return False
    if target.provider_model_id in KNOWN_TEXT_ONLY_BACKEND_MODELS:
        return False
    return True


def _resolve_excluded_models(
    cfg: dict[str, Any], exclude_models: list[str] | None
) -> set[str]:
    if not exclude_models:
        return set()
    models_ci = _build_ci_map(cfg["models"], "models")
    aliases_ci = _build_ci_map(cfg["aliases"], "aliases")
    resolved: set[str] = set()
    for raw in exclude_models:
        query = (raw or "").strip()
        if not query:
            raise DelegateError("--exclude-model must be non-empty")
        key = query.lower()
        if key in models_ci:
            resolved.add(models_ci[key])
        elif key in aliases_ci:
            target_name = cfg["aliases"][aliases_ci[key]]
            target_key = target_name.lower()
            if target_key not in models_ci:
                raise DelegateError(
                    f"--exclude-model alias {query!r} maps to unknown model {target_name!r}"
                )
            resolved.add(models_ci[target_key])
        else:
            raise DelegateError(f"unknown model or alias in --exclude-model: {query!r}")
    return resolved


def _order_slot_candidates(
    cfg: dict[str, Any],
    raw_candidates: list[str],
    *,
    kind: str,
    avoid_family: str | None = None,
    effort: str | None = None,
    harness: str | None = None,
    provider_model_id: str | None = None,
    mode: str | None = None,
    host: str | None = None,
    skipped_out: list[dict[str, Any]] | None = None,
    slot_num: int | None = None,
) -> list[ResolvedTarget]:
    resolved: list[ResolvedTarget] = []
    seen: set[str] = set()
    for query in raw_candidates:
        try:
            target = resolve_target(
                cfg,
                kind=kind,
                model_query=query,
                effort=effort,
                harness=harness,
                provider_model_id=provider_model_id,
                mode=mode,
                host=host,
            )
        except DelegateError as exc:
            if skipped_out is None:
                raise
            entry: dict[str, Any] = {
                "model": query,
                "harness": harness or "",
                "reason": str(exc),
            }
            if slot_num is not None:
                entry["slot"] = slot_num
            skipped_out.append(entry)
            continue
        if target.logical_model not in seen:
            seen.add(target.logical_model)
            resolved.append(target)

    avoid = infer_model_family(avoid_family)
    if not avoid:
        return resolved

    different = [t for t in resolved if infer_model_family(t.logical_model) != avoid]
    same = [t for t in resolved if infer_model_family(t.logical_model) == avoid]
    return different + same


def order_default_slots(
    cfg: dict[str, Any],
    *,
    kind: str,
    avoid_family: str | None = None,
    effort: str | None = None,
    harness: str | None = None,
    provider_model_id: str | None = None,
    mode: str | None = None,
    host: str | None = None,
    skipped_out: list[dict[str, Any]] | None = None,
) -> list[list[ResolvedTarget]]:
    """Build ordered fallback candidates for each configured default slot."""
    raw_slots = _normalize_default_slots(cfg.get("defaults", {}).get(kind))
    if not raw_slots:
        raise DelegateError(f"no default models configured for task kind {kind!r}")
    is_multi = len(raw_slots) > 1
    return [
        _order_slot_candidates(
            cfg,
            slot,
            kind=kind,
            avoid_family=avoid_family,
            effort=effort,
            harness=harness,
            provider_model_id=provider_model_id,
            mode=mode,
            host=host,
            skipped_out=skipped_out,
            slot_num=(idx + 1) if is_multi else None,
        )
        for idx, slot in enumerate(raw_slots)
    ]


def order_default_candidates(
    cfg: dict[str, Any],
    *,
    kind: str,
    avoid_family: str | None = None,
    effort: str | None = None,
    harness: str | None = None,
    provider_model_id: str | None = None,
    mode: str | None = None,
    host: str | None = None,
) -> list[ResolvedTarget]:
    """Build ordered default candidates for a task kind, optionally deprioritizing one model family."""
    raw_candidates = _flatten_default_slots(cfg.get("defaults", {}).get(kind) or [])
    if not raw_candidates:
        raise DelegateError(f"no default models configured for task kind {kind!r}")
    return _order_slot_candidates(
        cfg,
        raw_candidates,
        kind=kind,
        avoid_family=avoid_family,
        effort=effort,
        harness=harness,
        provider_model_id=provider_model_id,
        mode=mode,
        host=host,
    )


def _detached_paseo_env() -> dict[str, str]:
    env = os.environ.copy()
    for key in ("PASEO_AGENT_ID", "PASEO_WORKSPACE_ID", "PASEO_AGENT_CWD"):
        env.pop(key, None)
    return env


def _run_cmd(
    args: list[str], *, check: bool = True, env: dict[str, str] | None = None
) -> subprocess.CompletedProcess[str]:
    try:
        proc = subprocess.run(args, text=True, capture_output=True, env=env)
    except FileNotFoundError as exc:
        prog = args[0] if args else "<unknown>"
        hint = (
            "; when using Paseo MCP without the paseo CLI in PATH, pass --no-preflight "
            "and verify provider/model availability with MCP list_providers/list_models"
            if prog == "paseo"
            else ""
        )
        raise DelegateError(f"command not found: {prog!r}{hint}") from exc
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


def _enforce_host_provider_guard(
    target: ResolvedTarget,
    *,
    host: str | None,
    label: str = "",
    allow_host_provider: bool = False,
) -> bool:
    is_box_daemon = _is_box_daemon(host)
    is_host_provider = target.harness.endswith("-host") or label.startswith("宿主")
    if not is_box_daemon and is_host_provider and not allow_host_provider:
        suffix = f" ({label})" if label else ""
        raise DelegateError(
            f"provider {target.harness!r}{suffix} is host-privileged; "
            f"pass --allow-host-provider only with explicit human approval"
        )
    return is_host_provider


def _preflight_wait(remaining_delays: list[float]) -> bool:
    if not remaining_delays:
        return False
    time.sleep(remaining_delays.pop(0))
    return True


def preflight_target(
    target: ResolvedTarget,
    *,
    host: str | None,
    allow_host_provider: bool = False,
    retry_delays: tuple[float, ...] = PREFLIGHT_RETRY_DELAYS,
) -> dict[str, Any]:
    """Check provider availability, host-privilege boundary, model ID, and thinking option.

    Retries with short bounded backoff while a provider snapshot is still ``loading``,
    while failing fast on host-privilege guardrails, permanent provider states, and
    already-cached catalog mismatches.
    """
    base = paseo_base_cmd(host)
    remaining_delays = list(retry_delays)

    while True:
        providers = _parse_json_stdout(
            _run_cmd([*base, "provider", "ls", "--json"]), "paseo provider ls"
        )
        if not isinstance(providers, list):
            raise DelegateError("unexpected JSON from paseo provider ls")

        matched = next((p for p in providers if p.get("provider") == target.harness), None)
        if matched is None:
            available = [p.get("provider") for p in providers if p.get("status") == "available"]
            raise DelegateError(
                f"provider {target.harness!r} not found in Paseo; available: {', '.join(map(str, available))}"
            )

        label = str(matched.get("label") or "")
        is_host_provider = _enforce_host_provider_guard(
            target, host=host, label=label, allow_host_provider=allow_host_provider
        )

        status = matched.get("status")
        if status == "available":
            break
        if status == "loading" and _preflight_wait(remaining_delays):
            continue
        raise DelegateError(
            f"provider {target.harness!r} is not available (status={status!r})"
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
    if target.effort and thinking_ids and target.effort not in thinking_ids:
        raise DelegateError(
            f"effort {target.effort!r} is not supported by {target.harness}/{target.provider_model_id}; "
            f"supported: {', '.join(thinking_ids)}"
        )

    vision_supported: bool | None = None
    metadata = model_info.get("metadata")
    if isinstance(metadata, dict) and isinstance(metadata.get("supportsAttachments"), bool):
        vision_supported = metadata["supportsAttachments"]
    elif isinstance(model_info.get("supportsAttachments"), bool):
        vision_supported = model_info["supportsAttachments"]

    return {
        "provider_label": label,
        "is_host_provider": is_host_provider,
        "supported_thinking": thinking_ids,
        "vision_supported": vision_supported,
    }


def select_targets(
    cfg: dict[str, Any],
    *,
    kind: str,
    model_queries: list[str] | None,
    effort: str | None,
    harness: str | None,
    provider_model_id: str | None,
    mode: str | None,
    avoid_family: str | None,
    host: str | None,
    allow_host_provider: bool,
    no_preflight: bool,
    max_targets: int | None = None,
    tier: str | None = None,
    require_vision: bool = False,
    exclude_models: list[str] | None = None,
    slot: int | None = None,
    selected_slots_out: list[int] | None = None,
) -> tuple[list[ResolvedTarget], list[dict[str, Any] | None], list[dict[str, Any]]]:
    """Resolve explicit model(s) or select one passing candidate per default slot."""
    if tier is not None:
        if kind != "review":
            raise DelegateError(f"--tier is only valid for review tasks, not {kind!r}")
        if tier not in REVIEW_TIERS:
            raise DelegateError(f"unsupported --tier {tier!r}; expected {', '.join(REVIEW_TIERS)}")
    if slot is not None and slot < 1:
        raise DelegateError(f"--slot must be >= 1, got {slot}")

    excluded = _resolve_excluded_models(cfg, exclude_models)
    skipped: list[dict[str, Any]] = []
    queries = [q for q in (model_queries or []) if q is not None]
    if queries:
        if slot is not None:
            raise DelegateError("--slot cannot be combined with explicit --model")
        if tier == "routine" and len(queries) > 1:
            raise DelegateError("--tier routine allows at most one explicit --model target")
        if len(queries) > 1:
            if kind not in NON_MUTATING_KINDS:
                raise DelegateError(f"{kind} tasks do not support multiple --model targets")
            if provider_model_id:
                raise DelegateError("--provider-model-id cannot be used with multiple --model targets")
        targets: list[ResolvedTarget] = []
        preflights: list[dict[str, Any] | None] = []
        seen_models: set[str] = set()
        for query in queries:
            target = resolve_target(
                cfg,
                kind=kind,
                model_query=query,
                effort=effort,
                harness=harness,
                provider_model_id=provider_model_id,
                mode=mode,
                host=host,
            )
            if target.logical_model in seen_models:
                raise DelegateError(f"duplicate --model target {target.logical_model!r}")
            seen_models.add(target.logical_model)
            if no_preflight:
                _enforce_host_provider_guard(target, host=host, allow_host_provider=allow_host_provider)
                preflight = None
            else:
                preflight = preflight_target(target, host=host, allow_host_provider=allow_host_provider)
            if require_vision and not _target_supports_vision(target, preflight):
                raise DelegateError(
                    f"explicit model {target.logical_model!r} ({target.harness}/{target.provider_model_id}) "
                    f"does not support vision"
                )
            targets.append(target)
            preflights.append(preflight)
            if selected_slots_out is not None:
                selected_slots_out.append(len(targets))
            if max_targets is not None and len(targets) >= max_targets:
                break
        return targets, preflights, skipped

    effective_max = max_targets
    if tier == "routine" and slot is None:
        effective_max = 1 if effective_max is None else min(effective_max, 1)

    slots = order_default_slots(
        cfg,
        kind=kind,
        avoid_family=avoid_family,
        effort=effort,
        harness=harness,
        provider_model_id=provider_model_id,
        mode=mode,
        host=host,
        skipped_out=skipped,
    )
    if slot is not None:
        if slot > len(slots):
            raise DelegateError(
                f"--slot {slot} out of range for {kind!r} defaults ({len(slots)} slot(s) configured)"
            )
        indexed_slots = [(slot - 1, slots[slot - 1])]
        is_multi_slot = len(slots) > 1
    else:
        indexed_slots = list(enumerate(slots))
        is_multi_slot = len(slots) > 1

    if len(indexed_slots) > 1 and provider_model_id and (effective_max is None or effective_max > 1):
        raise DelegateError(
            "--provider-model-id cannot be used with multi-slot defaults; pass --model explicitly"
        )

    selected_targets: list[ResolvedTarget] = []
    selected_preflights: list[dict[str, Any] | None] = []
    chosen_models: set[str] = set()

    for slot_idx, candidates in indexed_slots:
        if effective_max is not None and len(selected_targets) >= effective_max:
            break
        for cand in candidates:
            if cand.logical_model in excluded:
                entry = {
                    "model": cand.logical_model,
                    "harness": cand.harness,
                    "reason": "excluded by --exclude-model",
                }
                if is_multi_slot:
                    entry["slot"] = slot_idx + 1
                skipped.append(entry)
                continue
            if cand.logical_model in chosen_models:
                entry = {
                    "model": cand.logical_model,
                    "harness": cand.harness,
                    "reason": "already selected by an earlier slot",
                }
                if is_multi_slot:
                    entry["slot"] = slot_idx + 1
                skipped.append(entry)
                continue
            if require_vision and not _target_supports_vision(cand, None):
                entry = {
                    "model": cand.logical_model,
                    "harness": cand.harness,
                    "reason": "model does not support vision",
                }
                if is_multi_slot:
                    entry["slot"] = slot_idx + 1
                skipped.append(entry)
                continue
            try:
                if no_preflight:
                    _enforce_host_provider_guard(
                        cand, host=host, allow_host_provider=allow_host_provider
                    )
                    preflight = None
                else:
                    preflight = preflight_target(
                        cand, host=host, allow_host_provider=allow_host_provider
                    )
                if require_vision and not _target_supports_vision(cand, preflight):
                    entry = {
                        "model": cand.logical_model,
                        "harness": cand.harness,
                        "reason": "model does not support vision",
                    }
                    if is_multi_slot:
                        entry["slot"] = slot_idx + 1
                    skipped.append(entry)
                    continue
                selected_targets.append(cand)
                selected_preflights.append(preflight)
                if selected_slots_out is not None:
                    selected_slots_out.append(slot_idx + 1)
                chosen_models.add(cand.logical_model)
                break
            except DelegateError as exc:
                entry = {"model": cand.logical_model, "harness": cand.harness, "reason": str(exc)}
                if is_multi_slot:
                    entry["slot"] = slot_idx + 1
                skipped.append(entry)

    if not selected_targets:
        reasons = "; ".join(f"{s['model']}({s['harness']}): {s['reason']}" for s in skipped)
        prefix = "no permitted default model" if no_preflight else "no available default model"
        raise DelegateError(f"{prefix} for task kind {kind!r}: {reasons}")

    return selected_targets, selected_preflights, skipped


def select_target(
    cfg: dict[str, Any],
    *,
    kind: str,
    model_query: str | None,
    effort: str | None,
    harness: str | None,
    provider_model_id: str | None,
    mode: str | None,
    avoid_family: str | None,
    host: str | None,
    allow_host_provider: bool,
    no_preflight: bool,
) -> tuple[ResolvedTarget, dict[str, Any] | None, list[dict[str, Any]]]:
    """Resolve explicit model or select first passing default candidate."""
    targets, preflights, skipped = select_targets(
        cfg,
        kind=kind,
        model_queries=[model_query] if model_query else None,
        effort=effort,
        harness=harness,
        provider_model_id=provider_model_id,
        mode=mode,
        avoid_family=avoid_family,
        host=host,
        allow_host_provider=allow_host_provider,
        no_preflight=no_preflight,
        max_targets=1,
    )
    return targets[0], preflights[0], skipped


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
    git_root = Path(
        _run_cmd(["git", "-C", str(root), "rev-parse", "--show-toplevel"]).stdout.strip()
    ).resolve()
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
        file_hashes[rel] = _hash_path_state(git_root, rel)
        if code[0] in ("R", "C") or code[1] in ("R", "C"):
            if idx < len(entries):
                orig = entries[idx].decode("utf-8", errors="surrogateescape")
                idx += 1
                file_hashes.setdefault(orig, _hash_path_state(git_root, orig))

    return {
        "cwd": str(root),
        "head": head,
        "diff_sha256": _sha256_bytes(diff_unstaged),
        "cached_diff_sha256": _sha256_bytes(diff_staged),
        "status": status_map,
        "file_hashes": file_hashes,
    }


def _validate_snapshot(snapshot: Any, label: str = "snapshot") -> dict[str, Any]:
    if not isinstance(snapshot, dict):
        raise DelegateError(f"invalid {label}: expected JSON object")
    required_str = ("cwd", "head", "diff_sha256", "cached_diff_sha256")
    for key in required_str:
        val = snapshot.get(key)
        if not isinstance(val, str) or not val.strip():
            raise DelegateError(f"invalid {label}: field {key!r} must be a non-empty string")
    for key in ("status", "file_hashes"):
        mapping = snapshot.get(key)
        if not isinstance(mapping, dict) or not all(
            isinstance(k, str) and isinstance(v, str) for k, v in mapping.items()
        ):
            raise DelegateError(f"invalid {label}: field {key!r} must be a string-to-string object")
    return snapshot


def _load_snapshot_file(path: Path) -> dict[str, Any]:
    try:
        raw = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise DelegateError(f"failed to read snapshot {path}: {exc}") from exc
    return _validate_snapshot(raw, f"snapshot {path}")


def compare_snapshots(before: dict[str, Any], after: dict[str, Any]) -> dict[str, Any]:
    """Compare two workspace content snapshots, catching edits even to already-modified files."""
    before = _validate_snapshot(before, "before snapshot")
    after = _validate_snapshot(after, "after snapshot")
    before_cwd = Path(before["cwd"]).expanduser().resolve()
    after_cwd = Path(after["cwd"]).expanduser().resolve()
    if before_cwd != after_cwd:
        raise DelegateError(
            f"snapshot cwd mismatch: before snapshot is for {before_cwd}, current target is {after_cwd}"
        )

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
        "cwd": str(after_cwd),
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
        if isinstance(item, dict)
        and (
            str(item.get("type") or "").lower() in ("error", "cancelled", "canceled", "aborted")
            or str(item.get("status") or "").lower() in ("cancelled", "canceled", "aborted")
        )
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


def _extract_workspace_id(payload: Any) -> str | None:
    if isinstance(payload, dict):
        for key in ("workspaceId", "WorkspaceId", "id", "Id"):
            val = payload.get(key)
            if isinstance(val, str) and val.strip():
                return val.strip()
        ws = payload.get("workspace")
        if isinstance(ws, dict):
            return _extract_workspace_id(ws)
    if isinstance(payload, list) and payload:
        return _extract_workspace_id(payload[0])
    return None


def _ls_agents(host: str | None) -> list[dict[str, Any]]:
    data = _parse_json_stdout(
        _run_cmd([*paseo_base_cmd(host), "ls", "-g", "-a", "--json"]), "paseo ls"
    )
    if not isinstance(data, list):
        raise DelegateError("unexpected JSON from paseo ls")
    return data


def _find_agent_in_ls(
    agents: list[dict[str, Any]], agent_id: str, *, exact: bool = False
) -> dict[str, Any] | None:
    needle = (agent_id or "").strip()
    if not needle:
        return None
    for item in agents:
        if str(item.get("id") or "").strip() == needle:
            return item
    if exact:
        return None
    prefix_matches = [
        item for item in agents if str(item.get("id") or "").strip().startswith(needle)
    ]
    if len(prefix_matches) == 1:
        return prefix_matches[0]
    return None


def _resolve_agent_identity(
    host: str | None, agent_id: str
) -> tuple[dict[str, Any], dict[str, Any], str | None]:
    """Resolve canonical agent Id via inspect, then look up its exact paseo ls entry."""
    inspected = _inspect_agent(host, agent_id)
    canonical_id = str(inspected.get("Id") or "").strip()
    if not canonical_id:
        raise DelegateError(f"cannot verify agent {agent_id!r}: paseo inspect returned no Id")
    ls_entry = _find_agent_in_ls(_ls_agents(host), canonical_id, exact=True)
    if ls_entry is None:
        raise DelegateError(
            f"cannot verify agent {agent_id!r} (canonical id {canonical_id!r}): not found in paseo ls"
        )
    kind_label = (ls_entry.get("labels") or {}).get("kind")
    return inspected, ls_entry, kind_label


def build_create_workspace_command(
    host: str | None,
    *,
    base_ref: str | None,
    new_branch: str | None = None,
    title: str | None = None,
    background: bool = True,
    isolation: str = "worktree",
    path: str | None = None,
    project: str | None = None,
) -> list[str]:
    cmd = [
        *paseo_base_cmd(host),
        "workspace",
        "create",
        "--json",
        "--isolation",
        isolation,
        "--background" if background else "--no-background",
    ]
    if isolation == "worktree":
        if not base_ref or not base_ref.strip():
            raise DelegateError("worktree requires --base (e.g. refs/remotes/origin/main)")
        cmd.extend(["--mode", "branch-off", "--base", base_ref.strip()])
    elif isolation == "local":
        if path is None:
            raise DelegateError("local workspace requires --path")
        if base_ref is not None or new_branch is not None:
            raise DelegateError("local workspace does not accept --base or --new-branch")
    else:
        raise DelegateError(f"unknown workspace isolation {isolation!r}")
    for flag, value in (("--new-branch", new_branch), ("--path", path), ("--project", project)):
        if value is not None:
            value = value.strip()
            if not value:
                raise DelegateError(f"{flag} must not be empty")
            cmd.extend([flag, value])
    if title:
        cmd.extend(["--title", title])
    return cmd


def _current_workspace_id(host: str | None) -> str:
    workspace_id = os.environ.get("PASEO_WORKSPACE_ID", "").strip()
    if workspace_id:
        return workspace_id
    caller_id = os.environ.get("PASEO_AGENT_ID", "").strip()
    if caller_id:
        caller = _find_agent_in_ls(_ls_agents(host), caller_id, exact=True)
        workspace_id = caller.get("workspaceId") if caller else None
        if isinstance(workspace_id, str) and workspace_id.strip():
            return workspace_id.strip()
    raise DelegateError(
        "cannot determine the caller workspace for exec; pass --workspace <workspace_id> "
        "or omit --current-workspace and pass --base for a new worktree"
    )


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
    if target.kind != "review" and round_num is not None:
        raise DelegateError(f"{target.kind} tasks do not use review --round")
    if target.kind == "review":
        if round_num is None:
            round_num = 1
        if round_num not in (1, 2, 3):
            raise DelegateError(f"review --round must be 1, 2, or 3 (max 3 rounds), got {round_num}")

    cmd = [*paseo_base_cmd(host), "run", "--json"]
    if target.kind == "spawn":
        if not workspace_id:
            raise DelegateError("spawn requires a workspace ID for paseo run")
        cmd.extend(["--no-wait", "--workspace", workspace_id])
    cmd.extend(["--provider", target.harness])
    cmd.extend(["--model", target.provider_model_id])
    if target.effort:
        cmd.extend(["--thinking", target.effort])
    if target.mode:
        cmd.extend(["--mode", target.mode])
    cmd.extend(["--title", title])
    if target.kind == "spawn":
        if task.startswith("-"):
            cmd.append("--")
        return [*cmd, task]

    cmd.extend(["--label", f"kind={target.kind}"])
    cmd.extend(["--label", f"model={target.logical_model}"])

    if target.kind == "review":
        cmd.extend(["--label", f"round={round_num}"])
    if workspace_id:
        cmd.extend(["--workspace", workspace_id])
    elif target.kind == "exec":
        if not base_ref:
            raise DelegateError("exec task requires --base for a new worktree")
        cmd.extend(["--new-workspace", "worktree", "--worktree-mode", "branch-off", "--base", base_ref])
        if new_branch:
            cmd.extend(["--new-branch", new_branch])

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
    expected_workspace_id: str | None = None,
    before_snapshot: dict[str, Any] | None = None,
    run_exit_code: int = 0,
    run_payload: Any = None,
    elapsed_seconds: float | None = None,
    inspected: dict[str, Any] | None = None,
    ls_entry: dict[str, Any] | None = None,
) -> dict[str, Any]:
    if inspected is None:
        inspected = _inspect_agent(host, agent_id)
    canonical_id = str(inspected.get("Id") or agent_id).strip()
    if ls_entry is None:
        ls_entry = _find_agent_in_ls(_ls_agents(host), canonical_id, exact=bool(inspected.get("Id")))
    logs = _logs_agent(host, canonical_id)
    reply_info = extract_turn_reply(logs, after_index=after_index)

    status = str(inspected.get("Status") or "")
    pending_perms = inspected.get("PendingPermissions") or []
    actual_workspace_id = ls_entry.get("workspaceId") if ls_entry is not None else None
    workspace_matches = actual_workspace_id == expected_workspace_id if expected_workspace_id is not None else None
    actual_cwd_raw = inspected.get("Cwd")
    actual_cwd = Path(actual_cwd_raw).expanduser().resolve() if actual_cwd_raw else None

    cwd_matches: bool | None = None
    if expected_cwd is not None:
        cwd_matches = actual_cwd is not None and actual_cwd == expected_cwd.expanduser().resolve()

    readonly_check: dict[str, Any] | None = None
    readonly_verified = True
    if before_snapshot is not None:
        readonly_verified = False
        if cwd_matches is True and actual_cwd is not None and actual_cwd.exists():
            after_snapshot = snapshot_workspace(actual_cwd)
            readonly_check = compare_snapshots(before_snapshot, after_snapshot)
            readonly_verified = bool(readonly_check["unchanged"])
        else:
            readonly_check = {
                "unchanged": False,
                "error": (
                    f"unable to verify read-only snapshot: cwd_matches={cwd_matches!r}, "
                    f"actual_cwd={str(actual_cwd) if actual_cwd else None!r}"
                ),
            }

    ls_verified = ls_entry is not None
    ls_status = str(ls_entry.get("status") or "") if ls_entry is not None else ""
    next_turn_pending = bool(ls_entry.get("nextTurnPending")) if ls_entry is not None else None
    if ls_entry is not None:
        bg_raw = ls_entry.get("backgroundWork")
        if isinstance(bg_raw, dict):
            bg_count_raw = bg_raw.get("count", 0)
            background_work_count: int | None = (
                bg_count_raw if isinstance(bg_count_raw, int) else (1 if bg_count_raw else 0)
            )
        else:
            background_work_count = 0
        waiting_raw = ls_entry.get("waitingOn", 0)
        waiting_on_count: int | None = (
            waiting_raw if isinstance(waiting_raw, int) else (1 if waiting_raw else 0)
        )
    else:
        background_work_count = None
        waiting_on_count = None

    run_status = ""
    if isinstance(run_payload, dict):
        run_status = str(run_payload.get("status") or run_payload.get("Status") or "")

    ls_status_ok = (not ls_status) or (ls_status in ("idle", "closed"))
    completed_normally = (
        run_exit_code == 0
        and run_status.lower() not in ("timeout", "error", "permission")
        and status in ("idle", "closed")
        and ls_verified
        and ls_status_ok
        and next_turn_pending is False
        and not pending_perms
        and background_work_count == 0
        and waiting_on_count == 0
        and not reply_info["turn_errors"]
        and bool(reply_info["final_reply"])
        and (workspace_matches is not False)
        and (cwd_matches is not False)
        and (before_snapshot is None or readonly_verified)
    )

    return {
        "agent_id": canonical_id,
        "workspace_id": actual_workspace_id,
        "expected_workspace_id": expected_workspace_id,
        "workspace_matches": workspace_matches,
        "status": status,
        "ls_status": ls_status or None,
        "next_turn_pending": next_turn_pending,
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
        "background_work_count": background_work_count,
        "waiting_on": waiting_on_count,
        "last_usage": inspected.get("LastUsage"),
        "parent_agent_id": inspected.get("ParentAgentId"),
        "readonly_check": readonly_check,
        **reply_info,
    }


def _agent_title(target: ResolvedTarget, title: str | None, round_num: int | None = None) -> str:
    if title is None:
        prefix = "session" if target.kind == "spawn" else target.kind
        if target.kind == "review":
            prefix = f"review R{round_num or 1}"
        title = f"{prefix}: {target.logical_model}"
    return _validate_agent_title(title)


def _validate_agent_title(title: str) -> str:
    title = title.strip()
    if not title:
        raise DelegateError("agent title must not be empty")
    units = _utf16_len(title)
    if units > 60:
        raise DelegateError(f"agent title exceeds 60 UTF-16 code units ({units})")
    return title


def build_mcp_create_agent_args(
    target: ResolvedTarget,
    *,
    title: str | None = None,
    workspace_id: str | None = None,
    round_num: int | None = None,
    background: bool | None = None,
    subscribe: bool | None = None,
    run_id: str | None = None,
    slot_num: int | None = None,
    attempt: int | None = None,
) -> dict[str, Any]:
    if target.kind != "review" and round_num is not None:
        raise DelegateError(f"{target.kind} tasks do not use review --round")
    if round_num is not None and (round_num < 1 or round_num > 3):
        raise DelegateError(f"review round must be 1, 2, or 3 (got {round_num})")
    if target.kind == "review" and round_num is None:
        round_num = 1

    if subscribe is None:
        subscribe = target.kind != "spawn"
    if target.kind == "spawn" and background is None:
        background = False

    settings: dict[str, Any] = {}
    if target.mode:
        settings["modeId"] = target.mode
    if target.effort:
        settings["thinkingOptionId"] = target.effort

    labels: dict[str, str] = {} if target.kind == "spawn" else {"kind": target.kind}
    if target.kind == "review" and round_num is not None:
        labels["round"] = str(round_num)
    if target.kind != "spawn":
        if run_id is not None:
            labels["run"] = _validate_run_id(run_id)
        if slot_num is not None:
            labels["slot"] = str(slot_num)
        if attempt is not None:
            labels["attempt"] = str(attempt)

    payload: dict[str, Any] = {
        "title": _agent_title(target, title, round_num),
        "provider": f"{target.harness}/{target.provider_model_id}",
        "settings": settings,
        "labels": labels,
        "subscribe": subscribe,
    }
    if background is not None:
        payload["background"] = background
    if workspace_id:
        payload["workspaceId"] = workspace_id
    return payload


def _utf16_len(text: str) -> int:
    return len(text.encode("utf-16-le")) // 2


def _format_fanout_title(base_title: str, logical_model: str, *, max_utf16: int = 60) -> str:
    base = base_title.strip()
    if not base:
        return ""
    suffix = f" ({logical_model})"
    if _utf16_len(base) + _utf16_len(suffix) <= max_utf16:
        return f"{base}{suffix}"
    budget = max_utf16 - _utf16_len(suffix)
    if budget <= 0:
        return f"{base}{suffix}"
    trimmed_chars: list[str] = []
    used = 0
    for ch in base:
        ch_units = _utf16_len(ch)
        if used + ch_units > budget:
            break
        trimmed_chars.append(ch)
        used += ch_units
    return f"{''.join(trimmed_chars).rstrip()}{suffix}"


def _validate_workspace_options(args: argparse.Namespace, *, current_workspace: bool = False) -> None:
    if args.workspace is not None:
        if current_workspace:
            raise DelegateError("--workspace and --current-workspace are mutually exclusive")
        if not args.workspace.strip():
            raise DelegateError("--workspace requires a non-empty workspace ID")
    if args.kind == "exec" and (args.workspace or current_workspace):
        if args.base is not None or args.new_branch is not None:
            raise DelegateError("cannot use --base or --new-branch with an existing workspace")


def cmd_resolve(args: argparse.Namespace) -> int:
    _validate_workspace_options(args)
    cfg = load_config(Path(args.config) if args.config else None)
    host = detect_paseo_host(args.host)
    targets, preflights, skipped = select_targets(
        cfg,
        kind=args.kind,
        model_queries=args.model,
        effort=args.effort,
        harness=args.harness,
        provider_model_id=args.provider_model_id,
        mode=args.mode,
        avoid_family=args.avoid_family,
        host=host,
        allow_host_provider=args.allow_host_provider,
        no_preflight=args.no_preflight,
        tier=args.tier,
        require_vision=args.vision,
        exclude_models=args.exclude_model,
        slot=args.slot,
    )

    is_fanout = len(targets) > 1
    create_workspace = args.kind in ("exec", "spawn") and not args.workspace
    mcp_previews: list[dict[str, Any]] = []
    preview_cmds: list[list[str]] = []
    for target in targets:
        per_title = (
            _format_fanout_title(args.title, target.logical_model)
            if is_fanout and args.title is not None
            else args.title
        )
        mcp_preview = build_mcp_create_agent_args(
            target,
            title=per_title,
            workspace_id=args.workspace,
            round_num=args.round,
        )
        mcp_previews.append(mcp_preview)
        preview_title = per_title or f"{target.kind}: <title>"
        preview_cmds.append(
            build_run_command(
                target,
                host=host,
                title=mcp_preview["title"] if target.kind == "spawn" else preview_title,
                task="<handoff>" if target.kind == "spawn" else "<delegation brief>",
                workspace_id="<created_workspace_id>" if create_workspace else args.workspace,
                round_num=args.round,
                wait_timeout=args.wait_timeout,
                no_wait=args.no_wait,
            )
        )

    workspace_create_preview = (
        build_create_workspace_command(
            host,
            base_ref=args.base or "refs/remotes/origin/main",
            new_branch=args.new_branch,
            title=mcp_previews[0]["title"] if args.kind == "spawn" else args.title,
            background=args.kind == "exec",
        )
        if create_workspace
        else None
    )
    output = {
        "config_path": cfg["config_path"],
        "config_loaded": cfg["config_loaded"],
        "host": host,
        "fanout": is_fanout,
        "target": targets[0].__dict__ if not is_fanout else None,
        "targets": [t.__dict__ for t in targets],
        "preflight": preflights[0] if not is_fanout else None,
        "preflights": preflights,
        "skipped_candidates": skipped,
        "mcp_create_agent": mcp_previews[0] if not is_fanout else None,
        "mcp_create_agents": mcp_previews,
        "workspace_create_command_preview": workspace_create_preview,
        "command_preview": preview_cmds[0] if not is_fanout else None,
        "command_previews": preview_cmds,
    }
    print(json.dumps(output, ensure_ascii=False, indent=2))
    return 0


def _select_launch_target(
    args: argparse.Namespace, host: str | None
) -> tuple[ResolvedTarget, list[dict[str, Any]]]:
    cfg = load_config(Path(args.config) if args.config else None)
    if args.model and len(args.model) > 1:
        raise DelegateError(f"delegate.py {args.subcommand} accepts at most one --model")
    target, _, skipped = select_target(
        cfg,
        kind=args.kind,
        model_query=args.model[0] if args.model else None,
        effort=args.effort,
        harness=args.harness,
        provider_model_id=args.provider_model_id,
        mode=args.mode,
        avoid_family=args.avoid_family,
        host=host,
        allow_host_provider=args.allow_host_provider,
        no_preflight=False,
    )
    return target, skipped


def _visible_workspace(host: str | None, workspace_id: str, env: dict[str, str]) -> dict[str, Any]:
    cmd = [*paseo_base_cmd(host), "workspace", "ls", "--background", "--json"]
    entries = _parse_json_stdout(_run_cmd(cmd, env=env), "paseo workspace ls")
    if not isinstance(entries, list):
        raise DelegateError("unexpected JSON from paseo workspace ls")
    for entry in entries:
        if isinstance(entry, dict) and entry.get("workspaceId") == workspace_id:
            if entry.get("background") is not False:
                raise DelegateError(f"workspace {workspace_id!r} is not confirmed visible (background=false)")
            return entry
    raise DelegateError(f"workspace {workspace_id!r} not found")


def _cleanup_failed_worktree(host: str | None, workspace_id: str, env: dict[str, str]) -> str:
    """Archive only when the agent listing confirms that the new worktree is empty."""
    try:
        for entry in _ls_agents(host):
            listed_id = entry.get("workspaceId") if isinstance(entry, dict) else None
            if not isinstance(listed_id, str) or not listed_id.strip():
                return "cannot verify an empty workspace"
            if listed_id.strip() == workspace_id:
                agent_id = _extract_agent_id(entry)
                return f"found agent_id={agent_id!r}" if agent_id else "workspace has an agent"
        _run_cmd([*paseo_base_cmd(host), "workspace", "archive", workspace_id], env=env)
    except Exception:
        # Cleanup is best effort and must not mask the original launch error.
        return "workspace cleanup could not be confirmed"
    return "archived empty worktree"


def _inspect_spawned_agent(host: str | None, agent_id: str) -> dict[str, Any]:
    inspected = _inspect_agent(host, agent_id)
    if not isinstance(inspected.get("Id"), str) or not inspected["Id"].strip():
        raise DelegateError("paseo inspect returned no valid Id")
    if "ParentAgentId" not in inspected:
        raise DelegateError("paseo inspect omitted ParentAgentId")
    status = str(inspected.get("Status") or "").strip().lower()
    if status in ("error", "archived"):
        raise DelegateError(f"agent status is {status}")
    if inspected.get("ArchivedAt"):
        raise DelegateError("agent is archived (ArchivedAt is set)")
    return inspected


def cmd_spawn(args: argparse.Namespace) -> int:
    host = detect_paseo_host(args.host)
    title = _validate_agent_title(args.title) if args.title is not None else None
    task = _read_task_text(args.task, args.task_file)
    workspace_id = args.workspace
    isolation = args.isolation or "worktree"
    ws_cmd = None
    if workspace_id is None:
        ws_cmd = build_create_workspace_command(
            host,
            isolation=isolation,
            base_ref=args.base,
            new_branch=args.new_branch,
            path=args.path,
            project=args.project,
            background=False,
        )
    else:
        if not workspace_id.strip():
            raise DelegateError("--workspace requires a non-empty workspace ID")
        if any(v is not None for v in (args.isolation, args.base, args.new_branch, args.path, args.project)):
            raise DelegateError(
                "--workspace cannot be combined with --isolation, --base, --new-branch, --path or --project"
            )

    target, skipped = _select_launch_target(args, host)
    if title is None:
        title = _agent_title(target, None)
    env = _detached_paseo_env()
    cwd = None
    if ws_cmd is not None:
        ws_cmd.extend(["--title", title])
        workspace = _parse_json_stdout(_run_cmd(ws_cmd, env=env), "paseo workspace create")
        workspace_id = _extract_workspace_id(workspace)
        if not workspace_id:
            raise DelegateError("paseo workspace create did not return a workspace id")
        if isinstance(workspace, dict):
            cwd = workspace.get("cwd")
    else:
        cwd = _visible_workspace(host, workspace_id, env).get("cwd")

    cmd = build_run_command(target, host=host, title=title, task=task, workspace_id=workspace_id)
    agent_id = None
    try:
        # A failed run can still return an agent ID. Do not echo the handoff or raw stdout.
        proc = _run_cmd(cmd, check=False, env=env)
        try:
            run_payload = json.loads(proc.stdout or "")
        except json.JSONDecodeError as exc:
            if not proc.returncode:
                raise DelegateError("paseo run returned non-JSON stdout") from exc
            run_payload = None
        agent_id = _extract_agent_id(run_payload)
        if proc.returncode:
            detail = (proc.stderr or "").replace(" ".join(cmd), "[command]")
            detail = detail.replace(task.strip(), "[prompt]").strip()[:400]
            raise DelegateError(f"paseo run failed (exit {proc.returncode}) {detail}".rstrip())
        if not agent_id:
            raise DelegateError("paseo run did not return an agent id")
    except (DelegateError, OSError, ValueError) as exc:
        context = f"workspace_id={workspace_id!r}"
        if agent_id:
            context += f" agent_id={agent_id!r}"
        elif ws_cmd is not None and isolation == "worktree":
            context += f" ({_cleanup_failed_worktree(host, workspace_id, env)})"
        raise DelegateError(f"launch failed for {context}: {exc}") from exc

    # Once an agent exists, leave its workspace intact even if verification fails.
    try:
        inspected = _inspect_spawned_agent(host, agent_id)
        detached = bool(inspected["ParentAgentId"])
        if detached:
            _run_cmd([*paseo_base_cmd(host), "agent", "detach", agent_id], env=env)
            inspected = _inspect_spawned_agent(host, agent_id)
            if inspected["ParentAgentId"]:
                raise DelegateError("agent still has a ParentAgentId after detach")
    except Exception as exc:
        raise DelegateError(
            f"verification failed for agent_id={agent_id!r} workspace_id={workspace_id!r}: {exc}"
        ) from exc

    if not cwd and isinstance(run_payload, dict):
        cwd = run_payload.get("cwd")
    output = {
        "agent_id": agent_id,
        "workspace_id": workspace_id,
        "cwd": inspected.get("Cwd") or cwd,
        "title": title,
        "parent_agent_id": inspected["ParentAgentId"],
        "detached": detached,
        "created_workspace": ws_cmd is not None,
        "target": target.__dict__,
        "skipped_candidates": skipped,
        "run_payload": run_payload,
    }
    print(json.dumps(output, ensure_ascii=False, indent=2))
    return 0


def cmd_run(args: argparse.Namespace) -> int:
    if args.kind not in DELEGATION_KINDS:
        raise DelegateError("run accepts exec, search or review. Use delegate.py spawn for a main session")
    _validate_workspace_options(args, current_workspace=args.current_workspace)
    host = detect_paseo_host(args.host)
    target_workspace_id = args.workspace
    if args.kind == "exec" and args.current_workspace:
        target_workspace_id = _current_workspace_id(host)
    task = _read_task_text(args.task, args.task_file)
    target, skipped = _select_launch_target(args, host)

    expected_cwd = Path(args.cwd).expanduser().resolve() if args.cwd else None
    if expected_cwd is None and args.workspace:
        expected_cwd = _resolve_workspace_cwd(host, target_workspace_id)
    elif expected_cwd is None and target.kind == "exec" and args.current_workspace:
        caller_cwd = os.environ.get("PASEO_AGENT_CWD", "").strip()
        expected_cwd = (
            Path(caller_cwd).expanduser().resolve() if caller_cwd
            else _resolve_workspace_cwd(host, target_workspace_id) or Path.cwd().resolve()
        )

    before_snapshot: dict[str, Any] | None = None
    if target.kind in NON_MUTATING_KINDS:
        if not args.workspace and not args.current_workspace:
            raise DelegateError(
                f"{target.kind} task requires --workspace <workspace_id> (or --current-workspace for the caller workspace)"
            )
        if expected_cwd is None and args.workspace:
            raise DelegateError(
                f"could not determine cwd for workspace {args.workspace!r} from paseo ls; pass --cwd explicitly"
            )
        if expected_cwd is None:
            expected_cwd = Path.cwd().resolve()
        before_snapshot = snapshot_workspace(expected_cwd)

    effective_round = args.round
    if target.kind != "review" and effective_round is not None:
        raise DelegateError(f"{target.kind} tasks do not use review --round")
    if target.kind == "review" and effective_round is None:
        effective_round = 1

    title = args.title
    if not title:
        if target.kind == "review":
            title = f"review R{effective_round}: {target.logical_model}"
        else:
            title = f"{target.kind}: {target.logical_model}"

    if target.kind == "exec" and not target_workspace_id:
        ws_cmd = build_create_workspace_command(
            host,
            base_ref=args.base,
            new_branch=args.new_branch,
            title=title,
        )
        ws_payload = _parse_json_stdout(_run_cmd(ws_cmd), "paseo workspace create")
        target_workspace_id = _extract_workspace_id(ws_payload)
        if not target_workspace_id:
            raise DelegateError(f"paseo workspace create did not return a workspace id: {ws_payload!r}")
        created_cwd = ws_payload.get("cwd") if isinstance(ws_payload, dict) else None
        if expected_cwd is None and isinstance(created_cwd, str) and created_cwd.strip():
            expected_cwd = Path(created_cwd).expanduser().resolve()

    cmd = build_run_command(
        target,
        host=host,
        title=title,
        task=task,
        workspace_id=target_workspace_id,
        round_num=effective_round,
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
        if not target_workspace_id:
            ls_entry = _find_agent_in_ls(_ls_agents(host), agent_id) or {}
            target_workspace_id = ls_entry.get("workspaceId")
        print(
            json.dumps(
                {
                    "agent_id": agent_id,
                    "workspace_id": target_workspace_id,
                    "target": target.__dict__,
                    "skipped_candidates": skipped,
                    "expected_cwd": str(expected_cwd) if expected_cwd else None,
                    "before_snapshot": before_snapshot,
                    "run_payload": run_payload,
                },
                ensure_ascii=False,
                indent=2,
            )
        )
        return 0

    try:
        result = _collect_agent_result(
            host,
            agent_id,
            after_index=0,
            expected_cwd=expected_cwd,
            expected_workspace_id=target_workspace_id,
            before_snapshot=before_snapshot,
            run_exit_code=proc.returncode,
            run_payload=run_payload,
            elapsed_seconds=elapsed,
        )
    except DelegateError as exc:
        result = {
            "agent_id": agent_id,
            "workspace_id": target_workspace_id,
            "completed_normally": False,
            "collect_error": str(exc),
            "run_exit_code": proc.returncode,
            "run_payload": run_payload,
            "elapsed_seconds": round(elapsed, 2),
            "expected_cwd": str(expected_cwd) if expected_cwd else None,
            "readonly_check": None,
        }
    result["target"] = target.__dict__
    result["skipped_candidates"] = skipped
    if before_snapshot is not None and not result["completed_normally"]:
        result["before_snapshot"] = before_snapshot
    print(json.dumps(result, ensure_ascii=False, indent=2))
    if result["readonly_check"] and not result["readonly_check"]["unchanged"]:
        return 3
    if not result["completed_normally"]:
        return 2
    return 0


def cmd_send(args: argparse.Namespace) -> int:
    host = detect_paseo_host(args.host)
    task = _read_task_text(args.task, args.task_file)

    inspected_before, _, kind_label = _resolve_agent_identity(host, args.agent_id)
    canonical_id = str(inspected_before["Id"]).strip()
    if kind_label == "review":
        raise DelegateError(
            f"refusing to send follow-up to review agent {canonical_id!r}; "
            f"start a fresh delegated agent for each review round"
        )
    if kind_label not in ("exec", "search"):
        raise DelegateError(
            f"refusing to send follow-up to agent {canonical_id!r} with missing or unsupported "
            f"kind label {kind_label!r}; expected 'exec' or 'search'"
        )

    expected_cwd: Path | None = None
    before_snapshot: dict[str, Any] | None = None
    if kind_label == "search":
        cwd_raw = inspected_before.get("Cwd")
        if not cwd_raw:
            raise DelegateError(f"cannot snapshot search agent {canonical_id!r}: inspect returned no Cwd")
        expected_cwd = Path(cwd_raw).expanduser().resolve()
        before_snapshot = snapshot_workspace(expected_cwd)

    before_logs = _logs_agent(host, canonical_id)
    before_count = len(before_logs.get("items") or [])

    with tempfile.NamedTemporaryFile("w", encoding="utf-8", suffix=".md", delete=False) as tf:
        tf.write(task)
        prompt_file = Path(tf.name)

    try:
        cmd = [*paseo_base_cmd(host), "send", "--json", "--prompt-file", str(prompt_file)]
        if args.no_wait:
            cmd.append("--no-wait")
        cmd.append(canonical_id)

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
                    "agent_id": canonical_id,
                    "before_item_count": before_count,
                    "expected_cwd": str(expected_cwd) if expected_cwd else None,
                    "before_snapshot": before_snapshot,
                    "send_exit_code": proc.returncode,
                    "send_payload": send_payload,
                },
                ensure_ascii=False,
                indent=2,
            )
        )
        return 0 if proc.returncode == 0 else 2

    try:
        result = _collect_agent_result(
            host,
            canonical_id,
            after_index=before_count,
            expected_cwd=expected_cwd,
            before_snapshot=before_snapshot,
            run_exit_code=proc.returncode,
            run_payload=send_payload,
            elapsed_seconds=elapsed,
        )
    except DelegateError as exc:
        result = {
            "agent_id": canonical_id,
            "completed_normally": False,
            "collect_error": str(exc),
            "run_exit_code": proc.returncode,
            "run_payload": send_payload,
            "elapsed_seconds": round(elapsed, 2),
            "expected_cwd": str(expected_cwd) if expected_cwd else None,
            "readonly_check": None,
        }
    result["before_item_count"] = before_count
    if before_snapshot is not None and not result["completed_normally"]:
        result["before_snapshot"] = before_snapshot
    print(json.dumps(result, ensure_ascii=False, indent=2))
    if result["readonly_check"] and not result["readonly_check"]["unchanged"]:
        return 3
    return 0 if result["completed_normally"] else 2


def cmd_collect(args: argparse.Namespace) -> int:
    expected_workspace_id = None
    if args.workspace is not None:
        expected_workspace_id = args.workspace.strip()
        if not expected_workspace_id:
            raise DelegateError("--workspace requires a non-empty workspace ID")
    host = detect_paseo_host(args.host)

    def inspect_delegation(agent_id: str) -> tuple[dict[str, Any], dict[str, Any], str]:
        inspected, ls_entry, kind_label = _resolve_agent_identity(host, agent_id)
        if kind_label not in DELEGATION_KINDS:
            raise DelegateError(
                f"cannot collect agent {agent_id!r}: missing or unsupported kind label "
                f"{kind_label!r}; expected one of {', '.join(DELEGATION_KINDS)}"
            )
        return inspected, ls_entry, kind_label

    inspected, ls_entry, kind_label = inspect_delegation(args.agent_id)
    canonical_id = str(inspected["Id"]).strip()
    elapsed = None
    wait_exit = 0
    wait_payload: Any = None
    if args.wait:
        started = time.monotonic()
        cmd = [*paseo_base_cmd(host), "wait", "--json"]
        if args.wait_timeout_seconds is not None:
            cmd.extend(["--timeout", str(args.wait_timeout_seconds)])
        cmd.append(canonical_id)
        proc = subprocess.run(cmd, text=True, capture_output=True)
        wait_exit = proc.returncode
        if (proc.stdout or "").strip():
            try:
                wait_payload = json.loads(proc.stdout)
            except json.JSONDecodeError:
                wait_payload = {"raw_stdout": proc.stdout.strip()}
        elapsed = time.monotonic() - started
        inspected, ls_entry, kind_label = inspect_delegation(canonical_id)

    before_snapshot: dict[str, Any] | None = None
    if args.before_snapshot:
        before_snapshot = _load_snapshot_file(Path(args.before_snapshot).expanduser())
    elif kind_label != "exec":
        raise DelegateError(
            f"collect for {kind_label} agent {inspected['Id']!r} requires --before-snapshot"
        )

    expected_cwd = (
        Path(args.cwd).expanduser().resolve()
        if args.cwd
        else (Path(before_snapshot["cwd"]).expanduser().resolve() if before_snapshot else None)
    )
    result = _collect_agent_result(
        host,
        canonical_id,
        after_index=args.after_index,
        expected_cwd=expected_cwd,
        expected_workspace_id=expected_workspace_id,
        before_snapshot=before_snapshot,
        run_exit_code=wait_exit,
        run_payload=wait_payload,
        elapsed_seconds=elapsed,
        inspected=inspected,
        ls_entry=ls_entry,
    )
    print(json.dumps(result, ensure_ascii=False, indent=2))
    if result["readonly_check"] and not result["readonly_check"]["unchanged"]:
        return 3
    if not result["completed_normally"]:
        return 2
    return 0


def _validate_run_id(run_id: str) -> str:
    rid = (run_id or "").strip()
    if not _RUN_ID_RE.fullmatch(rid):
        raise DelegateError(
            f"invalid run_id {run_id!r}; expected 1-64 ASCII letters, digits, '_' or '-'"
        )
    return rid


def _run_state_path(run_id: str) -> Path:
    return default_state_runs_dir() / f"{_validate_run_id(run_id)}.json"


def _save_run_state(state: dict[str, Any]) -> Path:
    rid = _validate_run_id(str(state.get("run_id") or ""))
    runs_dir = default_state_runs_dir()
    runs_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    os.chmod(runs_dir, 0o700)
    dest = runs_dir / f"{rid}.json"
    rendered = json.dumps(state, ensure_ascii=False, indent=2) + "\n"
    tmp_path: Path | None = None
    try:
        with tempfile.NamedTemporaryFile(
            "w", encoding="utf-8", dir=runs_dir, prefix=f".{rid}-", suffix=".tmp", delete=False
        ) as tf:
            tmp_path = Path(tf.name)
            os.chmod(tmp_path, 0o600)
            tf.write(rendered)
        os.replace(tmp_path, dest)
        tmp_path = None
    finally:
        if tmp_path is not None:
            tmp_path.unlink(missing_ok=True)
    return dest


def _load_run_state(run_id: str) -> dict[str, Any]:
    rid = _validate_run_id(run_id)
    path = _run_state_path(rid)
    if not path.exists():
        raise DelegateError(f"run state not found for {rid!r}: {path}")
    try:
        raw = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise DelegateError(f"failed to read run state {path}: {exc}") from exc
    if not isinstance(raw, dict) or raw.get("run_id") != rid or raw.get("kind") not in DELEGATION_KINDS:
        raise DelegateError(f"invalid run state file {path}")
    return raw


def _ls_workspaces(host: str | None) -> list[dict[str, Any]]:
    data = _parse_json_stdout(
        _run_cmd([*paseo_base_cmd(host), "workspace", "ls", "--background", "--json"]),
        "paseo workspace ls",
    )
    if not isinstance(data, list):
        raise DelegateError("unexpected JSON from paseo workspace ls")
    return [entry for entry in data if isinstance(entry, dict)]


def _is_active_workspace(entry: dict[str, Any]) -> bool:
    if entry.get("archivedAt"):
        return False
    status = str(entry.get("status") or "").strip().lower()
    return status != "archived"


def _find_workspace_by_id(host: str | None, workspace_id: str) -> dict[str, Any] | None:
    needle = (workspace_id or "").strip()
    if not needle:
        return None
    for entry in _ls_workspaces(host):
        if str(entry.get("workspaceId") or "").strip() == needle:
            return entry
    return None


def _find_workspace_by_cwd(host: str | None, target_cwd: Path) -> dict[str, Any] | None:
    wanted = target_cwd.expanduser().resolve()
    workspaces = _ls_workspaces(host)
    caller_ws = os.environ.get("PASEO_WORKSPACE_ID", "").strip()
    if caller_ws:
        for entry in workspaces:
            if (
                str(entry.get("workspaceId") or "").strip() == caller_ws
                and _is_active_workspace(entry)
                and entry.get("cwd")
            ):
                if Path(str(entry["cwd"])).expanduser().resolve() == wanted:
                    return entry
    # Never auto-reuse another task's hidden background workspace (which that task may archive).
    for entry in workspaces:
        if not _is_active_workspace(entry) or not entry.get("cwd"):
            continue
        if entry.get("background") is True:
            continue
        if Path(str(entry["cwd"])).expanduser().resolve() == wanted:
            return entry
    return None


def _git_main_checkout(target_cwd: Path) -> Path:
    resolved = target_cwd.expanduser().resolve()
    proc = _run_cmd(["git", "-C", str(resolved), "rev-parse", "--git-common-dir"], check=False)
    if proc.returncode == 0 and proc.stdout.strip():
        common = (resolved / proc.stdout.strip()).resolve()
        return common.parent if common.name == ".git" else common
    return resolved


def _extract_project_id(payload: Any) -> str | None:
    if isinstance(payload, dict):
        for key in ("projectId", "ProjectId", "id", "Id"):
            val = payload.get(key)
            if isinstance(val, str) and val.strip():
                return val.strip()
        nested = payload.get("project")
        if isinstance(nested, dict):
            return _extract_project_id(nested)
    elif isinstance(payload, list) and len(payload) == 1:
        return _extract_project_id(payload[0])
    return None


def _ensure_project_id(host: str | None, target_cwd: Path) -> str:
    main_checkout = _git_main_checkout(target_cwd)
    projects = _parse_json_stdout(
        _run_cmd([*paseo_base_cmd(host), "project", "ls", "--json"]),
        "paseo project ls",
    )
    if not isinstance(projects, list):
        raise DelegateError("unexpected JSON from paseo project ls")
    for entry in projects:
        if not isinstance(entry, dict) or not entry.get("path"):
            continue
        if Path(str(entry["path"])).expanduser().resolve() == main_checkout:
            pid = _extract_project_id(entry)
            if pid:
                return pid
    created = _parse_json_stdout(
        _run_cmd([*paseo_base_cmd(host), "project", "create", str(main_checkout), "--json"]),
        "paseo project create",
    )
    pid = _extract_project_id(created)
    if not pid:
        raise DelegateError(f"paseo project create did not return a project id for {main_checkout}")
    return pid


def _archive_workspace(host: str | None, workspace_id: str) -> bool:
    entry = _find_workspace_by_id(host, workspace_id)
    if entry is None or not _is_active_workspace(entry):
        return False
    _run_cmd([*paseo_base_cmd(host), "workspace", "archive", workspace_id])
    return True


def _build_mcp_payloads(
    targets: list[ResolvedTarget],
    *,
    title: str | None,
    workspace_id: str,
    round_num: int | None,
    run_id: str | None = None,
    slot_numbers: list[int] | None = None,
    attempts: list[int] | None = None,
) -> list[dict[str, Any]]:
    is_fanout = len(targets) > 1
    payloads: list[dict[str, Any]] = []
    for idx, target in enumerate(targets):
        per_title = (
            _format_fanout_title(title, target.logical_model)
            if is_fanout and title is not None
            else title
        )
        slot_num = slot_numbers[idx] if slot_numbers is not None else None
        attempt = attempts[idx] if attempts is not None else None
        payloads.append(
            build_mcp_create_agent_args(
                target,
                title=per_title,
                workspace_id=workspace_id,
                round_num=round_num,
                run_id=run_id,
                slot_num=slot_num,
                attempt=attempt,
            )
        )
    return payloads


def _require_git_repo(path: Path) -> Path:
    resolved = path.expanduser().resolve()
    if not resolved.exists():
        raise DelegateError(f"target directory does not exist: {resolved}")
    _run_cmd(["git", "-C", str(resolved), "rev-parse", "--show-toplevel"])
    return resolved


def _script_command_prefix() -> str:
    return f"python3 {Path(__file__).resolve()}"


def cmd_prepare(args: argparse.Namespace) -> int:
    if args.kind not in DELEGATION_KINDS:
        raise DelegateError("prepare accepts exec, search, or review")
    if args.kind != "review" and args.round is not None:
        raise DelegateError(f"{args.kind} tasks do not use review --round")
    if args.round is not None and args.round not in (1, 2, 3):
        raise DelegateError(f"review --round must be 1, 2, or 3, got {args.round}")

    if args.run_id is not None:
        conflict_flags = (
            args.workspace,
            args.current_workspace or None,
            args.cwd,
            args.base,
            args.new_branch,
            args.path,
            args.project,
            args.isolation,
        )
        if any(v is not None for v in conflict_flags):
            raise DelegateError(
                "--run-id cannot be combined with workspace, cwd, or branch creation options"
            )
        state = _load_run_state(args.run_id)
        if state["kind"] != args.kind:
            raise DelegateError(
                f"run {args.run_id!r} has kind {state['kind']!r}, does not match --kind {args.kind!r}"
            )
        effective_round = state.get("round")
        if args.round is not None and effective_round is not None and args.round != effective_round:
            raise DelegateError(
                f"run {args.run_id!r} is for review round {effective_round}, got --round {args.round}"
            )
        expected_slots = [str(s) for s in (state.get("expected_slots") or [])]
        effective_slot = args.slot
        if effective_slot is None:
            if len(expected_slots) == 1:
                effective_slot = int(expected_slots[0])
            elif len(expected_slots) > 1:
                raise DelegateError(
                    f"run {args.run_id!r} has multiple slots ({', '.join(expected_slots)}); "
                    f"pass --slot <n> to refill a specific slot"
                )
        if effective_slot is not None and expected_slots and str(effective_slot) not in expected_slots:
            raise DelegateError(
                f"--slot {effective_slot} is not part of run {args.run_id!r} slots ({', '.join(expected_slots)})"
            )
        if args.model and len(args.model) > 1:
            raise DelegateError(
                "prepare --run-id accepts at most one explicit --model per slot refill"
            )
        saved_config = state.get("explicit_config_path")
        if args.config is not None:
            explicit_cfg_path: Path | None = Path(args.config).expanduser().resolve()
        elif saved_config:
            explicit_cfg_path = Path(saved_config).expanduser().resolve()
        else:
            explicit_cfg_path = None
        effective_cfg = load_config(explicit_cfg_path, require_exists=explicit_cfg_path is not None)
        host = detect_paseo_host(args.host or state.get("host"))
        constraints = dict(state.get("selection_constraints") or {})
        effective_tier = args.tier
        if effective_tier is None and args.kind == "review" and not args.model and effective_slot is None:
            effective_tier = state.get("tier") or "routine"
        effective_vision = bool(args.vision or constraints.get("vision"))
        slot_mode_constraints = dict(state.get("slot_mode_constraints") or {})
        slot_models = dict(state.get("slot_models") or {})
        slot_harnesses = dict(state.get("slot_harnesses") or {})
        slot_attempts = dict(state.get("slot_attempts") or {})

        if args.mode is not None:
            effective_mode = args.mode
        elif effective_slot is not None and str(effective_slot) in slot_mode_constraints:
            effective_mode = slot_mode_constraints[str(effective_slot)].get("mode")
        else:
            effective_mode = constraints.get("mode")

        effective_effort = args.effort if args.effort is not None else constraints.get("effort")
        effective_harness = args.harness if args.harness is not None else constraints.get("harness")
        effective_avoid_family = (
            args.avoid_family if args.avoid_family is not None else constraints.get("avoid_family")
        )
        effective_allow_host = bool(
            args.allow_host_provider or constraints.get("allow_host_provider")
        )
        sibling_models: set[str] = set()
        effective_exclude = list(args.exclude_model or [])
        if effective_slot is not None:
            for slot_key, model_name in slot_models.items():
                if slot_key != str(effective_slot):
                    sibling_models.add(model_name)
                    if model_name not in effective_exclude:
                        effective_exclude.append(model_name)

        selected_slots: list[int] = []
        targets, preflights, skipped = select_targets(
            effective_cfg,
            kind=args.kind,
            model_queries=args.model,
            effort=effective_effort,
            harness=effective_harness,
            provider_model_id=args.provider_model_id,
            mode=effective_mode,
            avoid_family=effective_avoid_family,
            host=host,
            allow_host_provider=effective_allow_host,
            no_preflight=False,
            tier=effective_tier,
            require_vision=effective_vision,
            exclude_models=effective_exclude or None,
            slot=None if args.model else effective_slot,
            selected_slots_out=selected_slots,
        )
        if args.model and targets[0].logical_model in sibling_models:
            raise DelegateError(
                f"explicit --model {targets[0].logical_model!r} is already active in another slot of run {args.run_id!r}"
            )
        slot_numbers = [effective_slot] if effective_slot is not None else selected_slots
        if args.mode is None:
            for slot_num, target in zip(slot_numbers, targets):
                s_key = str(slot_num)
                mc = slot_mode_constraints.get(s_key)
                if mc and mc.get("mode") is not None:
                    bound_harness = mc.get("harness") or slot_harnesses.get(s_key)
                    if bound_harness and target.harness != bound_harness:
                        raise DelegateError(
                            f"refilling slot {slot_num} switched harness from {bound_harness!r} to "
                            f"{target.harness!r} while explicit --mode {mc['mode']!r} was constrained; "
                            f"pass --mode explicitly for {target.harness!r}"
                        )
        workspace_id = str(state["workspace_id"])
        next_attempts: list[int] = []
        for slot_num in slot_numbers:
            s_key = str(slot_num)
            next_attempts.append(int(slot_attempts.get(s_key, 1)) + 1)
        mcp_payloads = _build_mcp_payloads(
            targets,
            title=args.title,
            workspace_id=workspace_id,
            round_num=effective_round,
            run_id=state["run_id"],
            slot_numbers=slot_numbers,
            attempts=next_attempts,
        )
        prepared_models = list(state.get("prepared_models") or [])
        for slot_num, target, attempt in zip(slot_numbers, targets, next_attempts):
            s_key = str(slot_num)
            slot_models[s_key] = target.logical_model
            slot_harnesses[s_key] = target.harness
            slot_attempts[s_key] = attempt
            if args.mode is not None:
                slot_mode_constraints[s_key] = {"mode": args.mode, "harness": target.harness}
            if target.logical_model not in prepared_models:
                prepared_models.append(target.logical_model)
        state["prepared_models"] = prepared_models
        state["slot_models"] = slot_models
        state["slot_harnesses"] = slot_harnesses
        state["slot_attempts"] = slot_attempts
        state["slot_mode_constraints"] = slot_mode_constraints
        state_path = _save_run_state(state)
        is_fanout = len(targets) > 1
        output = {
            "run_id": state["run_id"],
            "state_path": str(state_path),
            "reused_run": True,
            "host": host,
            "kind": args.kind,
            "tier": effective_tier,
            "round": effective_round,
            "workspace_id": workspace_id,
            "project_id": state.get("project_id"),
            "created_workspace": bool(state.get("created_workspace")),
            "cwd": state.get("expected_cwd"),
            "snapshot_captured": state.get("before_snapshot") is not None,
            "fanout": is_fanout,
            "target": targets[0].__dict__ if not is_fanout else None,
            "targets": [t.__dict__ for t in targets],
            "preflight": preflights[0] if not is_fanout else None,
            "preflights": preflights,
            "skipped_candidates": skipped,
            "mcp_create_agent": mcp_payloads[0] if not is_fanout else None,
            "mcp_create_agents": mcp_payloads,
            "verify_command": f"{_script_command_prefix()} verify {state['run_id']} <agent_id...>",
        }
        print(json.dumps(output, ensure_ascii=False, indent=2))
        return 0

    explicit_cfg_path = Path(args.config).expanduser().resolve() if args.config else None
    cfg = load_config(explicit_cfg_path, require_exists=explicit_cfg_path is not None)

    _validate_workspace_options(args, current_workspace=args.current_workspace)
    if (args.workspace or args.current_workspace) and any(
        v is not None for v in (args.base, args.new_branch, args.path, args.project, args.isolation)
    ):
        raise DelegateError(
            "--workspace/--current-workspace cannot be combined with "
            "--isolation, --base, --new-branch, --path, or --project"
        )
    if args.base is not None and not args.base.strip():
        raise DelegateError("--base must not be empty")
    if args.new_branch is not None and not args.new_branch.strip():
        raise DelegateError("--new-branch must not be empty")

    effective_round = (args.round or 1) if args.kind == "review" else None
    effective_tier = args.tier
    if args.kind == "review" and effective_tier is None and not args.model and args.slot is None:
        effective_tier = "routine"

    # Pre-validate workspace plan before invoking preflight or creating any project/workspace.
    if args.workspace is None and not args.current_workspace:
        if args.isolation == "local" and (args.base is not None or args.new_branch is not None):
            raise DelegateError("--isolation local cannot be combined with --base or --new-branch")
        if args.new_branch is not None and not args.base:
            raise DelegateError("--new-branch requires --base for a worktree workspace")
        if args.kind == "exec":
            planned_isolation = args.isolation or (
                "local"
                if (args.path or args.cwd) and args.base is None and args.new_branch is None
                else "worktree"
            )
            if planned_isolation == "worktree" and not args.base:
                raise DelegateError(
                    "exec prepare requires --base for a new worktree, "
                    "or --workspace / --current-workspace to reuse an existing workspace"
                )
            if planned_isolation == "local" and not (args.path or args.cwd):
                raise DelegateError("local workspace requires --path or --cwd")
        else:
            if args.isolation == "worktree" and not args.base:
                raise DelegateError("--isolation worktree requires --base")
            planned_isolation = "worktree" if args.base else "local"
        if planned_isolation == "local" and (args.base is not None or args.new_branch is not None):
            raise DelegateError("local workspace cannot be combined with --base or --new-branch")
    else:
        planned_isolation = None

    host = detect_paseo_host(args.host)
    selected_slots = []
    targets, preflights, skipped = select_targets(
        cfg,
        kind=args.kind,
        model_queries=args.model,
        effort=args.effort,
        harness=args.harness,
        provider_model_id=args.provider_model_id,
        mode=args.mode,
        avoid_family=args.avoid_family,
        host=host,
        allow_host_provider=args.allow_host_provider,
        no_preflight=False,
        tier=effective_tier,
        require_vision=args.vision,
        exclude_models=args.exclude_model,
        slot=args.slot,
        selected_slots_out=selected_slots,
    )

    run_id = f"run_{secrets.token_hex(6)}"
    slot_numbers = [args.slot] if args.slot is not None else selected_slots
    initial_attempts = [1] * len(targets)

    # Validate agent titles before creating any Paseo project or workspace.
    _build_mcp_payloads(
        targets,
        title=args.title,
        workspace_id="wks_validation_placeholder",
        round_num=effective_round,
        run_id=run_id,
        slot_numbers=slot_numbers,
        attempts=initial_attempts,
    )

    workspace_id: str
    project_id: str | None = args.project.strip() if args.project else None
    created_workspace = False
    expected_cwd: Path | None = None
    before_snapshot: dict[str, Any] | None = None

    if args.workspace is not None:
        workspace_id = args.workspace.strip()
        ws_entry = _find_workspace_by_id(host, workspace_id)
        ws_cwd = (
            Path(str(ws_entry["cwd"])).expanduser().resolve()
            if ws_entry and ws_entry.get("cwd")
            else _resolve_workspace_cwd(host, workspace_id)
        )
        if args.cwd:
            req_cwd = Path(args.cwd).expanduser().resolve()
            if ws_cwd is not None and ws_cwd != req_cwd:
                raise DelegateError(
                    f"--cwd {req_cwd} does not match workspace {workspace_id!r} cwd {ws_cwd}"
                )
            expected_cwd = req_cwd
        else:
            expected_cwd = ws_cwd
        if args.kind in NON_MUTATING_KINDS:
            if expected_cwd is None:
                raise DelegateError(
                    f"could not determine cwd for workspace {workspace_id!r}; pass --cwd explicitly"
                )
            if not expected_cwd.exists():
                raise DelegateError(f"target cwd does not exist: {expected_cwd}")
            before_snapshot = snapshot_workspace(expected_cwd)
    elif args.current_workspace:
        workspace_id = _current_workspace_id(host)
        ws_entry = _find_workspace_by_id(host, workspace_id)
        if ws_entry and ws_entry.get("cwd"):
            expected_cwd = Path(str(ws_entry["cwd"])).expanduser().resolve()
        elif os.environ.get("PASEO_AGENT_CWD", "").strip():
            expected_cwd = Path(os.environ["PASEO_AGENT_CWD"].strip()).expanduser().resolve()
        else:
            expected_cwd = _resolve_workspace_cwd(host, workspace_id) or Path.cwd().resolve()
        if args.cwd:
            req_cwd = Path(args.cwd).expanduser().resolve()
            if req_cwd != expected_cwd:
                raise DelegateError(
                    f"--cwd {req_cwd} does not match current workspace {workspace_id!r} cwd {expected_cwd}"
                )
        if args.kind in NON_MUTATING_KINDS:
            if not expected_cwd.exists():
                raise DelegateError(f"target cwd does not exist: {expected_cwd}")
            before_snapshot = snapshot_workspace(expected_cwd)
    elif planned_isolation == "worktree":
        source_path = _require_git_repo(Path(args.path or args.cwd or Path.cwd()))
        if project_id is None:
            project_id = _ensure_project_id(host, source_path)
        ws_title = args.title or _agent_title(targets[0], None, effective_round)
        ws_cmd = build_create_workspace_command(
            host,
            isolation="worktree",
            base_ref=args.base,
            new_branch=args.new_branch,
            path=str(source_path) if (args.path or args.cwd) else None,
            project=project_id,
            title=ws_title,
            background=True,
        )
        ws_payload = _parse_json_stdout(_run_cmd(ws_cmd), "paseo workspace create")
        created_id = _extract_workspace_id(ws_payload)
        if not created_id:
            raise DelegateError(f"paseo workspace create did not return a workspace id: {ws_payload!r}")
        workspace_id = created_id
        created_workspace = True
        created_cwd = ws_payload.get("cwd") if isinstance(ws_payload, dict) else None
        if isinstance(created_cwd, str) and created_cwd.strip():
            expected_cwd = Path(created_cwd).expanduser().resolve()
        if args.kind in NON_MUTATING_KINDS:
            try:
                if expected_cwd is None or not expected_cwd.exists():
                    raise DelegateError(
                        f"cannot snapshot created worktree {workspace_id!r}: missing cwd {expected_cwd!r}"
                    )
                before_snapshot = snapshot_workspace(expected_cwd)
            except Exception:
                _cleanup_failed_worktree(host, workspace_id, os.environ.copy())
                raise
    else:
        # Local directory target (existing workspace reuse for search/review, or hidden local workspace).
        target_cwd = Path(args.cwd or args.path or Path.cwd()).expanduser().resolve()
        if not target_cwd.exists():
            raise DelegateError(f"target directory does not exist: {target_cwd}")
        expected_cwd = target_cwd
        if args.kind in NON_MUTATING_KINDS:
            before_snapshot = snapshot_workspace(expected_cwd)
        existing = (
            _find_workspace_by_cwd(host, expected_cwd)
            if args.kind in NON_MUTATING_KINDS and args.isolation != "local"
            else None
        )
        if existing is not None:
            workspace_id = str(existing["workspaceId"]).strip()
            created_workspace = False
        else:
            if project_id is None:
                project_id = _ensure_project_id(host, expected_cwd)
            ws_title = args.title or _agent_title(targets[0], None, effective_round)
            ws_cmd = build_create_workspace_command(
                host,
                isolation="local",
                base_ref=None,
                path=str(expected_cwd),
                project=project_id,
                title=ws_title,
                background=True,
            )
            ws_payload = _parse_json_stdout(_run_cmd(ws_cmd), "paseo workspace create")
            created_id = _extract_workspace_id(ws_payload)
            if not created_id:
                raise DelegateError(
                    f"paseo workspace create did not return a workspace id: {ws_payload!r}"
                )
            workspace_id = created_id
            created_workspace = True

    mcp_payloads = _build_mcp_payloads(
        targets,
        title=args.title,
        workspace_id=workspace_id,
        round_num=effective_round,
        run_id=run_id,
        slot_numbers=slot_numbers,
        attempts=initial_attempts,
    )
    state = {
        "version": 1,
        "run_id": run_id,
        "created_at": time.time(),
        "host": host,
        "explicit_config_path": str(Path(args.config).expanduser().resolve()) if args.config else None,
        "kind": args.kind,
        "tier": effective_tier,
        "round": effective_round,
        "workspace_id": workspace_id,
        "project_id": project_id,
        "created_workspace": created_workspace,
        "workspace_isolation": planned_isolation,
        "expected_cwd": str(expected_cwd) if expected_cwd is not None else None,
        "prepared_target_count": len(targets),
        "expected_slots": [str(s) for s in slot_numbers],
        "slot_models": {str(s): t.logical_model for s, t in zip(slot_numbers, targets)},
        "slot_harnesses": {str(s): t.harness for s, t in zip(slot_numbers, targets)},
        "slot_attempts": {str(s): 1 for s in slot_numbers},
        "slot_mode_constraints": (
            {str(s): {"mode": args.mode, "harness": t.harness} for s, t in zip(slot_numbers, targets)}
            if args.mode is not None
            else {}
        ),
        "prepared_models": [t.logical_model for t in targets],
        "selection_constraints": {
            "mode": args.mode,
            "vision": bool(args.vision),
            "effort": args.effort,
            "harness": args.harness,
            "avoid_family": args.avoid_family,
            "allow_host_provider": bool(args.allow_host_provider),
        },
        "before_snapshot": before_snapshot,
        "agent_after_indices": {},
    }
    state_path = _save_run_state(state)

    is_fanout = len(targets) > 1
    output = {
        "run_id": run_id,
        "state_path": str(state_path),
        "reused_run": False,
        "host": host,
        "kind": args.kind,
        "tier": effective_tier,
        "round": effective_round,
        "workspace_id": workspace_id,
        "project_id": project_id,
        "created_workspace": created_workspace,
        "cwd": str(expected_cwd) if expected_cwd is not None else None,
        "snapshot_captured": before_snapshot is not None,
        "fanout": is_fanout,
        "target": targets[0].__dict__ if not is_fanout else None,
        "targets": [t.__dict__ for t in targets],
        "preflight": preflights[0] if not is_fanout else None,
        "preflights": preflights,
        "skipped_candidates": skipped,
        "mcp_create_agent": mcp_payloads[0] if not is_fanout else None,
        "mcp_create_agents": mcp_payloads,
        "verify_command": f"{_script_command_prefix()} verify {run_id} <agent_id...>",
    }
    print(json.dumps(output, ensure_ascii=False, indent=2))
    return 0


def cmd_verify(args: argparse.Namespace) -> int:
    if args.cleanup and args.keep_workspace:
        raise DelegateError("--cleanup and --keep-workspace are mutually exclusive")
    state = _load_run_state(args.run_id)
    run_id = state["run_id"]
    if args.cleanup and state["kind"] == "exec":
        raise DelegateError(
            "verify --cleanup is not allowed for exec runs; integrate changes first, then run delegate.py cleanup"
        )
    host = detect_paseo_host(args.host or state.get("host"))
    expected_workspace_id = str(state.get("workspace_id") or "").strip() or None
    expected_cwd_raw = state.get("expected_cwd")
    expected_cwd = Path(expected_cwd_raw).expanduser().resolve() if expected_cwd_raw else None
    before_snapshot = state.get("before_snapshot")
    after_indices = dict(state.get("agent_after_indices") or {})
    expected_slots = [str(s) for s in (state.get("expected_slots") or [])]
    slot_attempts = dict(state.get("slot_attempts") or {})

    ls_agents = _ls_agents(host)
    seen_canonical: set[str] = set()
    verified_slots: set[str] = set()
    agent_results: list[dict[str, Any]] = []

    for raw_id in args.agent_ids:
        inspected = _inspect_agent(host, raw_id)
        canonical_id = str(inspected.get("Id") or raw_id).strip()
        if not canonical_id:
            raise DelegateError(f"cannot verify agent {raw_id!r}: paseo inspect returned no Id")
        if canonical_id in seen_canonical:
            raise DelegateError(f"duplicate agent_id in verify: {canonical_id!r}")
        seen_canonical.add(canonical_id)

        ls_entry = _find_agent_in_ls(ls_agents, canonical_id, exact=True)
        labels = (ls_entry.get("labels") or {}) if isinstance(ls_entry, dict) else {}
        label_errors: list[str] = []
        if labels.get("kind") != state["kind"]:
            label_errors.append(
                f"expected label kind={state['kind']!r}, got {labels.get('kind')!r}"
            )
        if state["kind"] == "review" and state.get("round") is not None:
            if str(labels.get("round") or "") != str(state["round"]):
                label_errors.append(
                    f"expected label round={str(state['round'])!r}, got {labels.get('round')!r}"
                )
        if str(labels.get("run") or "") != run_id:
            label_errors.append(
                f"expected label run={run_id!r}, got {labels.get('run')!r}"
            )
        agent_slot = str(labels.get("slot") or "")
        if expected_slots:
            if agent_slot not in expected_slots:
                label_errors.append(
                    f"expected label slot in {expected_slots!r}, got {labels.get('slot')!r}"
                )
            elif agent_slot in verified_slots:
                label_errors.append(f"duplicate agent for slot {agent_slot!r}")
            else:
                expected_attempt = slot_attempts.get(agent_slot)
                if expected_attempt is not None and str(labels.get("attempt") or "") != str(expected_attempt):
                    label_errors.append(
                        f"expected label attempt={str(expected_attempt)!r} for slot {agent_slot!r}, "
                        f"got {labels.get('attempt')!r}"
                    )
                else:
                    verified_slots.add(agent_slot)

        prev_idx = int(after_indices.get(canonical_id, 0))
        res = _collect_agent_result(
            host,
            canonical_id,
            after_index=prev_idx,
            expected_cwd=expected_cwd,
            expected_workspace_id=expected_workspace_id,
            before_snapshot=None,
            inspected=inspected,
            ls_entry=ls_entry,
        )
        # In MCP verify, require settled idle status (not closed while active).
        if res["status"] != "idle" or (res["ls_status"] is not None and res["ls_status"] != "idle"):
            label_errors.append(
                f"expected settled idle status, got status={res['status']!r} ls_status={res['ls_status']!r}"
            )
        if label_errors:
            res["label_errors"] = label_errors
            res["completed_normally"] = False
        agent_results.append(res)

    readonly_check: dict[str, Any] | None = None
    if before_snapshot is not None:
        if expected_cwd is not None and expected_cwd.exists():
            after_snapshot = snapshot_workspace(expected_cwd)
            readonly_check = compare_snapshots(before_snapshot, after_snapshot)
        else:
            readonly_check = {
                "unchanged": False,
                "error": f"expected cwd does not exist for snapshot verification: {expected_cwd!r}",
            }

    all_agents_ok = all(a["completed_normally"] for a in agent_results)
    readonly_ok = (readonly_check is None) or bool(readonly_check["unchanged"])
    ok = all_agents_ok and readonly_ok
    all_slots_covered = (
        verified_slots == set(expected_slots)
        if expected_slots
        else len(agent_results) >= int(state.get("prepared_target_count") or 1)
    )

    if args.cleanup and ok and not all_slots_covered:
        raise DelegateError(
            f"refusing --cleanup on partial batch: verified slots {sorted(verified_slots)!r} "
            f"do not cover all expected slots {expected_slots!r}"
        )

    should_cleanup = False
    if ok:
        if args.cleanup:
            should_cleanup = True
        elif args.keep_workspace:
            should_cleanup = False
        elif state["kind"] == "review" and all_slots_covered:
            should_cleanup = True

    workspace_archived = False
    state_cleaned = False
    cleanup_error: str | None = None

    if should_cleanup:
        try:
            if state.get("created_workspace") and expected_workspace_id:
                workspace_archived = _archive_workspace(host, expected_workspace_id)
        except DelegateError as exc:
            cleanup_error = str(exc)
        if cleanup_error is None:
            _run_state_path(run_id).unlink(missing_ok=True)
            state_cleaned = True
    elif ok and state["kind"] in ("exec", "search"):
        for res in agent_results:
            after_indices[res["agent_id"]] = res["total_log_items"]
        state["agent_after_indices"] = after_indices
        _save_run_state(state)

    output = {
        "run_id": run_id,
        "kind": state["kind"],
        "round": state.get("round"),
        "ok": ok,
        "all_slots_covered": all_slots_covered,
        "workspace_id": expected_workspace_id,
        "created_workspace": bool(state.get("created_workspace")),
        "expected_cwd": str(expected_cwd) if expected_cwd is not None else None,
        "readonly_check": readonly_check,
        "workspace_archived": workspace_archived,
        "state_cleaned": state_cleaned,
        "cleanup_error": cleanup_error,
        "cleanup_command": (
            None if state_cleaned else f"{_script_command_prefix()} cleanup {run_id}"
        ),
        "agents": agent_results,
    }
    print(json.dumps(output, ensure_ascii=False, indent=2))
    if readonly_check is not None and not readonly_check["unchanged"]:
        return 3
    if not ok:
        return 2
    return 0


def cmd_cleanup(args: argparse.Namespace) -> int:
    state = _load_run_state(args.run_id)
    run_id = state["run_id"]
    host = detect_paseo_host(args.host or state.get("host"))
    workspace_id = str(state.get("workspace_id") or "").strip() or None
    created_workspace = bool(state.get("created_workspace"))

    workspace_archived = False
    if created_workspace and workspace_id:
        workspace_archived = _archive_workspace(host, workspace_id)

    _run_state_path(run_id).unlink(missing_ok=True)
    output = {
        "run_id": run_id,
        "workspace_id": workspace_id,
        "created_workspace": created_workspace,
        "workspace_archived": workspace_archived,
        "state_cleaned": True,
    }
    print(json.dumps(output, ensure_ascii=False, indent=2))
    return 0


def cmd_snapshot(args: argparse.Namespace) -> int:
    cwd = Path(args.cwd).expanduser().resolve()
    if not cwd.exists():
        raise DelegateError(f"snapshot directory does not exist: {cwd}")
    current = snapshot_workspace(cwd)
    if args.compare:
        before = _load_snapshot_file(Path(args.compare).expanduser())
        diff = compare_snapshots(before, current)
        print(json.dumps(diff, ensure_ascii=False, indent=2))
        return 0 if diff["unchanged"] else 3

    rendered = json.dumps(current, ensure_ascii=False, indent=2)
    if args.out:
        out_path = Path(args.out).expanduser()
        out_path.parent.mkdir(parents=True, exist_ok=True)
        out_path.write_text(rendered + "\n", encoding="utf-8")
        print(
            json.dumps(
                {"snapshot_path": str(out_path.resolve()), "cwd": str(cwd), "git_head": current.get("head")},
                ensure_ascii=False,
                indent=2,
            )
        )
        return 0

    print(rendered)
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="delegate.py",
        description="Delegate Paseo tasks or start an independent main session.",
    )
    sub = parser.add_subparsers(dest="subcommand", required=True)

    def add_common_target_args(p: argparse.ArgumentParser) -> None:
        p.add_argument(
            "--model",
            action="append",
            help=(
                "Logical model name or alias (e.g. gpt, astra, opus); omit to use [defaults]. "
                "Repeat in resolve for explicit parallel search/review fan-out"
            ),
        )
        p.add_argument(
            "--avoid-family",
            help="Move this model family to the end of each default list (default: keep configured order)",
        )
        p.add_argument("--effort", help="Override thinking effort (--thinking)")
        p.add_argument("--harness", help="Override Paseo provider/harness")
        p.add_argument("--provider-model-id", help="Override backend model ID for the final harness")
        p.add_argument("--mode", help="Override Paseo --mode")
        p.add_argument("--config", help="Override models.toml path")
        p.add_argument("--host", help="Explicit Paseo --host endpoint")
        p.add_argument("--allow-host-provider", action="store_true", help="Allow host-privileged providers")
        p.add_argument("--title", help="Agent title")
        p.add_argument("--base", help="Base ref for a new worktree (e.g. refs/remotes/origin/main)")
        p.add_argument("--new-branch", help="Optional new branch name for a new worktree")
        p.add_argument("--workspace", help="Use an existing workspace by ID")

    def add_round_and_wait_args(p: argparse.ArgumentParser) -> None:
        p.add_argument("--round", type=int, help="Review round number (1, 2, or 3)")
        p.add_argument("--wait-timeout", default=DEFAULT_WAIT_TIMEOUT, help="Wait timeout (default: 10m)")
        p.add_argument("--no-wait", action="store_true", help="Return immediately after launching agent")

    def add_selection_filter_args(p: argparse.ArgumentParser) -> None:
        p.add_argument(
            "--tier",
            choices=REVIEW_TIERS,
            help="Review risk tier: routine (single model) or high-risk (parallel fan-out)",
        )
        p.add_argument(
            "--vision",
            action="store_true",
            help="Require vision-capable model(s) (skips known text-only candidates)",
        )
        p.add_argument(
            "--exclude-model",
            action="append",
            help="Skip this model or alias during default candidate resolution (repeatable)",
        )
        p.add_argument(
            "--slot",
            type=int,
            help="1-based default slot index to resolve (e.g. when refilling one failed parallel slot)",
        )

    p_resolve = sub.add_parser("resolve", help="Resolve model/defaults/harness/mode/effort and preview command")
    p_resolve.add_argument("--kind", required=True, choices=VALID_KINDS)
    add_common_target_args(p_resolve)
    add_selection_filter_args(p_resolve)
    add_round_and_wait_args(p_resolve)
    p_resolve.add_argument(
        "--no-preflight",
        action="store_true",
        help="Skip Paseo CLI preflight in resolve (static *-host guard still applies; verify label/model via MCP)",
    )
    p_resolve.set_defaults(func=cmd_resolve)

    p_prepare = sub.add_parser(
        "prepare",
        help="Prepare an MCP delegation run: resolve models, ensure hidden workspace/project, and capture before-snapshot",
    )
    p_prepare.add_argument("--kind", required=True, choices=DELEGATION_KINDS)
    add_common_target_args(p_prepare)
    add_selection_filter_args(p_prepare)
    p_prepare.add_argument("--round", type=int, help="Review round number (1, 2, or 3)")
    p_prepare.add_argument("--cwd", help="Target directory for search/review or local exec workspace")
    p_prepare.add_argument(
        "--current-workspace",
        action="store_true",
        help="Reuse the caller workspace instead of creating or searching for a workspace",
    )
    p_prepare.add_argument("--isolation", choices=("worktree", "local"), help="New workspace type")
    p_prepare.add_argument("--path", help="Source checkout for a worktree or directory for local workspace")
    p_prepare.add_argument("--project", help="Existing project ID for a new workspace")
    p_prepare.add_argument(
        "--run-id",
        help="Reuse an existing run's workspace and before-snapshot (e.g. to refill one failed slot)",
    )
    p_prepare.set_defaults(func=cmd_prepare)

    p_verify = sub.add_parser(
        "verify",
        help="Verify completion invariants, extract full replies, check read-only snapshot, and optionally clean up",
    )
    p_verify.add_argument("run_id", help="Run ID returned by delegate.py prepare")
    p_verify.add_argument("agent_ids", nargs="+", help="One or more launched Paseo agent IDs")
    p_verify.add_argument("--host", help="Explicit Paseo --host endpoint")
    p_verify.add_argument(
        "--cleanup",
        action="store_true",
        help="Archive temporary workspace (if created by prepare) and remove run state when verification succeeds",
    )
    p_verify.add_argument(
        "--keep-workspace",
        action="store_true",
        help="Keep temporary workspace and run state even when auto-cleanup would otherwise run",
    )
    p_verify.set_defaults(func=cmd_verify)

    p_cleanup = sub.add_parser(
        "cleanup",
        help="Archive a temporary workspace created by prepare and remove its run state",
    )
    p_cleanup.add_argument("run_id", help="Run ID returned by delegate.py prepare")
    p_cleanup.add_argument("--host", help="Explicit Paseo --host endpoint")
    p_cleanup.set_defaults(func=cmd_cleanup)

    p_run = sub.add_parser("run", help="Launch a delegated agent for an exec, search, or review task")
    p_run.add_argument("--kind", required=True, metavar="{" + ",".join(DELEGATION_KINDS) + "}")
    add_common_target_args(p_run)
    add_round_and_wait_args(p_run)
    p_run.add_argument("--task", help="Inline delegation brief")
    p_run.add_argument("--task-file", help="Path to UTF-8 delegation brief file, or '-' for stdin")
    p_run.add_argument("--cwd", help="Expected target cwd for verification and search/review snapshots")
    p_run.add_argument(
        "--current-workspace",
        action="store_true",
        help="Use the caller workspace instead of specifying --workspace or creating a worktree",
    )
    p_run.set_defaults(func=cmd_run)

    p_spawn = sub.add_parser("spawn", help="Start an independent visible main session")
    add_common_target_args(p_spawn)
    p_spawn.add_argument("--task", help="Inline handoff prompt")
    p_spawn.add_argument("--task-file", help="Path to UTF-8 handoff prompt, or '-' for stdin")
    p_spawn.add_argument("--isolation", choices=("worktree", "local"), help="New workspace type (default: worktree)")
    p_spawn.add_argument("--path", help="Source checkout for a worktree or required directory for local")
    p_spawn.add_argument("--project", help="Existing project ID for a new workspace")
    p_spawn.set_defaults(func=cmd_spawn, kind="spawn")

    p_send = sub.add_parser(
        "send",
        help="Send follow-up instructions to an existing exec or search agent (refuses review agents)",
    )
    p_send.add_argument("agent_id", help="Existing exec or search agent ID")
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
    p_collect.add_argument("--workspace", help="Expected workspace ID to verify against agent workspaceId")
    p_collect.add_argument(
        "--before-snapshot",
        help="Before-run snapshot JSON to verify target-worktree immutability (required for search/review; exit 3 if changed)",
    )
    p_collect.set_defaults(func=cmd_collect)

    p_snap = sub.add_parser(
        "snapshot",
        help="Capture or compare a workspace content snapshot (for non-mutating search and review tasks)",
    )
    p_snap.add_argument("cwd", help="Target workspace directory to snapshot")
    p_snap.add_argument("--out", help="Write snapshot JSON to this file")
    p_snap.add_argument(
        "--compare",
        help="Compare current workspace state against a previously saved snapshot JSON (exit 3 if changed)",
    )
    p_snap.set_defaults(func=cmd_snapshot)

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
