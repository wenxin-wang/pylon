# The starting point, from the human

This is a workshop for developing system configs and tools, to bootstrap my working/
entertaining environments. Heavily developed by LLM.

# The rules, from the agents

pylon will gradually replace [uraj](https://github.com/wenxin-wang/uraj). Rules for
agents are in [AGENTS.md](AGENTS.md); changing the area table below needs the
human's approval.

Pylon is licensed under [MIT](LICENSE).

Run commands from a checkout with `bin/pylon`; `bin/pylon --help` lists the
available subcommands. The entry point uses Python 3.11 or later.

## Areas

The human should be able to explain every row in their own words.

Each area is an ongoing responsibility with a standard to maintain. Projects
pursue specific outcomes and end when those outcomes are reached. Reference
material belongs in Resources; inactive material worth keeping goes in Archives.

Active work is listed in the [project index](docs/projects/README.md), with its
agreed order in [priorities](docs/priorities.md).

Migration boundaries and work carried over from uraj are tracked in
[uraj-migration](docs/projects/261119-uraj-migration/README.md).

| Area | Level | Standard to maintain | Depends on | Entry |
|---|---|---|---|---|
| skills | operate | Keeps approved global skills available to Claude Code, Codex and Qoder CLI, global preferences available to Claude Code, Codex, OpenCode, Google Antigravity and Qoder CLI, and approved global hooks available to host Claude Code and boxed Codex, OpenCode and Antigravity CLI; checks source approval and box policy format, and distributes the same approved agent policies to all boxes | boxes (policy distribution only) | [docs/skills.md](docs/skills.md) |
| guix-packages | operate | Keeps Guix packages buildable from pinned inputs, with checked runtime dependencies and documented update and build recovery procedures | | [docs/guix-packages.md](docs/guix-packages.md) |
| boxes | operate | Keeps long-lived agent boxes running within approved boundaries, with persistent state and checked recovery, credential access and service access | skills, guix-packages | [docs/boxes.md](docs/boxes.md) |
| secrets | explain | Keeps the boundary between public pylon code, plaintext private host configs, and SOPS-encrypted secrets enforceable, with host SSH-derived age identities and minimal-privilege runtime decryption | | [docs/secrets.md](docs/secrets.md) |
| hosts | operate | Keeps layered Guix System hosts (`lappie` and future `hypie`/`storie`), live ISO builds, and shared standalone Guix Home / foreign-distro desktop environments evaluable, switchable and recoverable | guix-packages, boxes, secrets | [docs/hosts.md](docs/hosts.md) |

Levels: **use** (the human knows what it does and how to use it), **operate** (the
human also knows what it touches and how to turn it off), **explain** (the human
understands the design).
Shared implementation and its responsible area's level are at least that of any
area depending on that implementation.
