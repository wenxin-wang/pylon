---
description: Codex local skill discovery, symlink support, name collisions and refresh limits
category: agents
sources:
  - https://learn.chatgpt.com/docs/build-skills
checked: 2026-12-04
---

# Local Codex skills

The official Build skills page documents user skills at `~/.agents/skills` and
repository skills in `.agents/skills` directories from the working directory up
to the repository root. Codex follows symlinked skill directories. Same-name
skills are not merged; both can appear in selectors.

The page says changes are detected automatically, with a restart if an update
does not appear. This is current documentation, not evidence for a particular
installed version or an already-running session.

Inference: writable discovery directories can contain local skills alongside
links to a read-only source. Discovery alone does not establish that a skill's
scripts, binary dependencies or runtime permissions are available; verify an
actual invocation in the target execution environment.
