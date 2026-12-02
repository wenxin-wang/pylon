# pylon

A public repo: host configs, sandboxes for coding agents, and the tools around them.
Mostly developed by agents; a human reviews and merges on GitHub. It will gradually
replace uraj (`wenxin-wang/uraj`).

pylon is a workshop. **Before any work, read the workshop skill in full**: the
conventions shared by all workshops (PARA, areas and levels, docs, projects, resources, PRs,
voice). It is a global skill, installed as `~/.claude/skills/workshop/` or
`~/.agents/skills/workshop/`; if neither is there, read
`~/.local/share/agent-policies/agent-policy/skills/workshop/SKILL.md`, and if that is missing
too, stop and ask the human. This file
holds the rules that must always hold and what is specific to pylon; where the two
disagree, this file wins.

## Entry points

- [README](README.md): the area table. Which responsibilities are maintained, their
  standards and levels, where to start. **Written for the human**, one page at most.
- [Glossary](docs/glossary.md): one name per concept; register a new term before
  using it.
- [Priority order](docs/priorities.md): the human's current order of outcomes across
  projects, the reasons, and work still to be placed. Read it when choosing what to
  work on next; progress stays in each project's `TODO.md`.
- Resources: human-facing topic material goes in `docs/resources/` when first
  needed; agent-facing external knowledge is in `llm-wiki/`, discovered through its
  generated index. Archives of inactive projects, areas and resources go in
  `docs/archive/`.
- Projects (status in each `TODO.md`):
  - [agent-policy](docs/projects/261120-agent-policy/README.md): a private repo for
    agents' standing instructions and permissions.
  - [contained-agent-v2](docs/projects/261126-contained-agent-v2/README.md): agents work
    in long-lived boxes with Podman inside, one box per piece of work.
  - [reflection](docs/projects/261122-reflection/README.md): agents review past work on
    a timer and turn lessons into PRs for the human.
  - [agent-collaboration](docs/projects/261130-agent-collaboration/README.md): designing
    how agents delegate, hand off work, and review results before the human reviews them.
  - [sketchpad-migration](docs/projects/261130-sketchpad-migration/README.md): reviewing
    sketchpad's old content and PRs with the human, and moving what is worth keeping.
  - [uraj-migration](docs/projects/261119-uraj-migration/README.md): moving modules
    over from uraj.

## Languages

- The main languages are C/C++ and Python. Code in "explain" areas uses only these.
- Guile only where Guix requires it (packages, services, system and Home configs).
  Put logic in Python or C where possible, and keep Guile code readable for the
  human: plain, few macros, nothing clever.
- Any other language needs approval. To try one, put it in a "use" area or under
  `exp/`.

## Layout

Follows https://trop.in/blog/a-sane-directory-structure-for-software-projects.

| Directory | Contents |
|---|---|
| `src/<lang>/pylon/...` | Code. `<lang>` is `c`, `python`, `guile`, or `guix` |
| `test/<lang>/pylon/...` | Tests, mirroring the `src` paths |
| `bin/` | Thin entry points: parse arguments, call into `src` |
| `env/` | Deployment configs |
| `exp/<name>_<yyyymmdd>/` | One-off scripts and experiments; `src` and `env` never reference them |
| `vendor/` | Third-party code and submodules, never modified |
| `docs/` | Area entries and guides, projects, human-facing resources, and archives |
| `llm-wiki/` | Agent-facing external knowledge resources, see the workshop skill |
| `.claude/`, `.codex/` | Hooks for Claude Code and Codex (the llm-wiki index); Claude Code's local files ignored |
| `out/`, `tmp/` | Run outputs, not in git |

## pylon-specific

- `docs/` and the glossary follow the workshop skill. The first section of
  `README.md` ("from the human") is in the human's own voice.
- PR topics: an area name, or `docs`, `env`, `layout`, `exp`.
- Don't link to or mention private material outside the repo: this repo is public.

## Must

- Never commit directly to `main`, never merge PRs; the human merges.
- Never commit plaintext secrets, private keys, tokens, or host-private configs.
- Never deploy to a host or restart services (`guix system reconfigure`,
  `guix deploy`, `guix home reconfigure`, `herd restart`, etc.) unless the human
  explicitly asks in this session.
- Never modify `vendor/`.
- Reread `AGENTS.md` on `origin/main` before committing or opening a PR; old sessions
  may miss new rules.
- Confirm scope before starting; stop and ask where a change would overturn something
  the human has decided.
