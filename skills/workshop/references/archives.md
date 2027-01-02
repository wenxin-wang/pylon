# Archives

Before archiving, put conclusions needed for current work in active area docs and
Resources, and promote any implementation still needed into `src/`. Move retained
material and repair links and executable path references in the same PR; retain
the inputs and instructions needed to reproduce experiments:

- Projects: move the whole directory to `docs/archive/projects/`, remove the active
  index entry. Completed/cancelled projects record that status and evidence/reason
  in `TODO.md`. Temporarily blocked or paused work can stay open while still intended;
  work set aside with no active plan can be archived with its last status and reason.
- Experiments and project workspaces: move to `exp/archive/<original-name>/`.
  Agents may archive an inactive independent experiment directly in a PR
  (explaining why and verifying nothing depends on it) so the human decides on
  merge.
  Archive a project's workspace in the same PR that archives the project, including
  completion, cancellation or work set aside, without a separate approval for each
  workspace item. Material still in active use must first have an active home.
- Areas: after the human agrees retirement and responsibilities end or transfer,
  move `<area>.md` and `<area>/` to `docs/archive/areas/`. Update active entries and
  remove superseded operational instructions and implementation.
- Resources: retain useful inactive topics in `docs/archive/resources/`, outside
  active indexes. Keep sources and raw material still cited by any retained page.

On revival, restore active entry links and recheck facts and decisions.
