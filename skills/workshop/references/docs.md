# Writing and maintaining docs

- **Living docs** describe current responsibilities or reusable knowledge, undated.
  Area entries and guides begin with `领域：` naming their area(s) and linking to
  their entries; an area entry can name itself and link to the area table. Shared
  guides list all responsible areas and have one canonical copy. Workshop-wide docs
  (glossary, priorities, project index) use `范围：整个 workshop`. Independent topic
  resources need no area; add related-area links when useful.
- Area directories hold living docs only. A usage change updates its guide in the
  same PR; living docs describe what is on `main` after merge. Keep current reasons,
  remove superseded descriptions and finished-work narratives; git keeps history.
  Remove replaced docs, scripts and comments in the same PR. Deleting and merging
  docs are real work.
- Use HTML when diagrams or layout require it; apply the same naming, placement and
  lifecycle rules. READMEs, TODOs, AGENTS, skills, glossary and area entries stay
  markdown and link to it. CDN libraries must be version-pinned; do not copy
  third-party code. Update living figures when facts change.

## Resources

Resources collect research, reading notes, comparisons and reusable examples. A
topic entry says what it answers and links to its material. Consult related topics
before researching; update an existing one rather than duplicating it. Preserve
sources and distinguish verified facts, outside claims and inferences. A resource
does not commit the human to further work. Project evidence stays with its project;
repo facts, decisions and maintenance rules stay in human-facing docs.
