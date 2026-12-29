# Project workflow and priorities

## Define and plan

Ask before starting a new project unless the current request already authorizes it.
Follow-up work is a step in an existing project when it serves that project's outcome.
Use `docs/projects/<yymmdd>-<project>/` and the project template; add the project to
`docs/projects/README.md` with links to its outcome definition and `TODO.md`.

- `README.md`: goal, expected outcomes, affected areas, background, open questions,
  decisions and document links. Explain whose difficulty is resolved, what becomes
  possible or known, observable acceptance criteria, and this stage's scope boundary.
  Name dependencies as the specific capability or decision needed, rather than
  assuming a whole other project must finish. Include real deadlines when relevant.
- Establish the near-term outcome before steps; design or research can be an outcome
  when it answers an agreed question or enables a decision. Medium/long horizons are
  optional, have no fixed duration, and tentative outcomes remain proposals. A date
  is a commitment only when agreed by the human.
- `TODO.md`: link the selected outcome; keep a concise current status and numbered
  checklist of remaining steps. Do not turn `TODO.md` into a running diary; git and
  PRs keep history.
- Design: `<topic>-design.md`, one per topic, edited in place while active; retain
  why and fold verified conclusions here (or in the PR description) instead of
  creating a dated record file for every check.
- Records: `<topic>-<kind>-<yyyymmdd>.md` (`measure`, `review`, `debug`, `deploy`)
  only when a standalone record is genuinely needed for future reference.
- Handoff: `step-<n>-handoff.md` when another session needs it.

## Advance and close

The first line under `TODO.md`'s heading states **in progress**, **waiting on the
human** (link the decision needed), or **paused** (reason) while unarchived. Show the
state after the PR merges: review/merge waits are visible on GitHub and are never
project status. A completed step names its conclusion, evidence, PR and next step.
The final step also closes the project when its agreed outcome is reached.

Open questions list options, costs and a recommendation; the human decides.
"决定" lists only the human's current decisions, one dated conclusion per line.
Replace overturned decisions in place. At each step's end before the PR, combine
related lines; replace decisions now held in a design, living doc or skill with
links there. Git keeps history.

Compare results with acceptance criteria, link evidence and name anything unmet.
Continue an agreed next stage within authorized scope; otherwise propose the next
outcome. A cancellation or reduced outcome needs the human's decision. Before
archiving, update area entries/guides, retain reusable knowledge in Resources, and
tidy used resources. Every decision needed for ongoing work must have an active
home; archive the rest with the project under the [archive rules](archives.md).
Archive any `exp/` workspace in the same PR as its project, repairing links and
execution paths together.

## Prioritize

`docs/priorities.md` holds the human's current ordered outcomes, each linked to its
project definition with a reason for its position. Include deliberately deferred
work and why. Keep progress in each `TODO.md`; do not rank every idea or impose a
fixed number of active projects.

Create the file and entry link when an order is first agreed; consolidate an
existing order into it in the same PR without changing the human's choices. An
unset order requires a proposal only when choosing between outcomes needs it.

Recommend using benefit, urgency, dependencies, effort and the human's design/review
time; explain what would be delayed. Waiting on the human does not itself give
priority. The human resolves competing outcomes; update priorities and affected
project definitions/progress together. Existing decisions need no reconfirmation.

Revisit the order when an outcome is reached, a dependency/deadline materially
changes, or the human redirects. Routine progress updates only `TODO.md`; a PR
changing order explains the tradeoff. Keep current choices; git keeps history.
