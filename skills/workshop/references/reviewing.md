# Reviewing pull requests

- Calibrate strictness to the PR's actual stakes and risk tier (following
  `agent-collaboration` proportionality and stop rules); reporting zero findings
  is a good outcome when nothing materially hurts correctness, clarity, or
  decisions. Assess reusable workflows, conventions and skills through a concrete
  use case.
- For human-facing docs (`README.md`, `docs/`, `docs/glossary.md`, `TODO.md`),
  apply the workshop's human-reading standard: flag cramped lines packing
  multiple rules, tangled phrasing, or unnecessary glossary terms that plain
  words or a single doc could handle—without nitpicking wording when the
  meaning is already clear.
- Classify findings by realistic worst-case impact (`Blocker`, `Deferrable`,
  `Low-impact`) with location, fix and verification; separate human-only
  decisions. When reviewing directly on GitHub, post each round as one PR comment
  (`Review round N: changes requested` or `ready to merge`) with the reviewed
  commit.
- Authors answer each round with fixes and commits, or reasons for leaving
  findings; the next round reviews the new commit.
