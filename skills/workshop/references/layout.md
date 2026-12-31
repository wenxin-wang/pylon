# Workshop layout

## Entry points and PARA

Organize work and information by current use, following [PARA](https://fortelabs.com/blog/para/):

| Category | Meaning | Default location |
|---|---|---|
| Projects | A specific outcome with an observable completion condition | `docs/projects/<yymmdd>-<project>/` |
| Areas | Ongoing responsibilities with standards to maintain | `docs/<area>.md`, guides at `docs/<area>/<topic>-guide.md` |
| Resources | Topics of ongoing interest or learning; reusable reference material | `docs/resources/<topic>.md` for the human; `llm-wiki/` for agents |
| Archives | Inactive material from the other three categories worth retaining | `docs/archive/` |

PARA organizes work and information; code, tests, configs and outputs follow the
defaults below. `AGENTS.md` records workshop-specific differences and may also
override the locations above. Create directories only when needed. A project can
affect several areas or explore a responsibility not yet adopted; a resource need
not belong to any project or area.

Keep each changing list in one place:

- `README.md`: the human's entry, one page at most, with the **area table**: areas,
  standards, levels, implementation dependencies and entry links.
- `docs/projects/README.md`: the active project index, linking each project's outcome
  definition and `TODO.md`; progress and status stay in that `TODO.md`.
- `docs/priorities.md`: the human's agreed outcome order, created when first agreed.
- `AGENTS.md`: standing rules and links to these entry points; no project inventory,
  project status or task history. Follow links to discover current work.

## Implementation and workspace layout

| Path | Contents |
|---|---|
| `src/<lang>/<namespace>/...` | Maintained implementation, grouped by language and the repo's namespace |
| `test/<lang>/<namespace>/...` | Tests mirroring the implementation paths |
| `bin/` | Thin command entry points: parse arguments and call `src/` |
| `env/` | Deployment and runtime configuration |
| `exp/<yymmdd>-<name>/` | Independent experiments or a project's working material |
| `exp/archive/<original-name>/` | Archived experiments and project workspaces |
| `vendor/` | Third-party code and submodules; never modify them |
| `out/`, `tmp/` | Run outputs and temporary files, kept out of git |

Use markdown and lowercase kebab-case names except `README.md`, `TODO.md`,
`AGENTS.md`, `SKILL.md`. No READMEs in code directories.

Use language names such as `python` or `c`; the repo declares its namespace and
approved implementation languages in `AGENTS.md`. Implementation modules need not
match areas one-to-one: an area's `docs/<area>.md` links its implementation and
explains its responsibilities; a shared module may serve several areas. Do not
require a separate module table or a `docs/<module>.md` for every module.

An independent experiment uses its start date and a kebab-case topic name, for
example `exp/261203-ssh-agent/`. It need not create or belong to a project. A project
workspace uses the same directory name as its project, for example
`exp/261201-learn-clojure/`, linked from the project's `README.md`. It may hold
tutorials, reading notes, exercises and experiments, organized as the work needs.
Project outcomes, decisions and progress stay in the project documents. Maintained
guides and reusable references belong in area guides or Resources.

Agents may choose any programming language and internal directory structure inside
`exp/<yymmdd>-<name>/`; prose follows the repo's documentation language unless
`AGENTS.md` says otherwise. This does not authorize new external dependencies or
deployment. Use `exp/` for technical spikes, prototypes, and iterative research
workspaces that will archive when the experiment or project ends; edit or rewrite
in place rather than adding backwards-compatibility layers between experiment
versions. Put code meant for ongoing maintenance or reuse directly in `src/`,
following the repo's implementation language and area requirements. Maintained
implementation, tests, command entry points and deployment configuration must not
depend on `exp/` or its archive; promote needed code into `src/` first. For
workspace archival, see [Archives](archives.md).

## Skills

Global skills live in top-level `skills/<name>/` of a source repo (such as `pylon`
for public skills or a private policy repo), installed from `main` by pylon's skills
area—do not place `SKILL.md` directories under `src/`. Repo-specific skills live in
`.claude/skills/<name>/` with `.agents/skills` symlinked to `.claude/skills`; tools
load them from the checked-out branch. Workshop-wide conventions go through a PR
to the global skill's source repo.
