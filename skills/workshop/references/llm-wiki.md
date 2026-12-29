# Agent resources: llm-wiki

A workshop may have an `llm-wiki/`: knowledge and material that agents care about and
the human does not read (research, comparisons, the gist of outside docs), so the same
thing isn't looked up again every session. It is in git, so a public workshop's
llm-wiki holds only what may be public; private material goes to a private workshop.

```
llm-wiki/
  <topic>.md   one page per topic; always flat, no subdirectories
  raw/         material with no stable URL (an agent's own research write-up, an
               excerpt of a page that will go away)
```

A page starts with frontmatter:

```markdown
---
description: one sentence, under 100 characters, what this page answers
category: agents
sources:
  - https://...
  - raw/20261122-xxx.md
  - zotero://select/items/ABCD1234 (title, author, page)
checked: 2026-11-22
---
```

- **Index**: the entrypoint's startup command reads `llm-wiki/` at the repo root
  and prints nothing outside a repo. It prints each page's name and description,
  grouped by category; when the list would be too long it prints categories and
  counts. `--categories` lists them all and `--category <name>` lists one.
  Problems show as `! ...` lines: fix those in pages you touch, mention the rest to
  the human. It only reads. There is no committed `index.md`.
- **Category**: choose by the page's reusable knowledge topic. Check existing
  categories (`--categories`) and the glossary first; reuse a suitable category
  and its established name. Create a new category only when none fits. An area
  name may be used when it accurately describes the topic. If unsure where a page
  belongs, whether categories overlap, or whether a new category is needed,
  discuss it with the human.
- **Before research**, check the index and read related pages. If `checked` is too old
  for the topic, verify the sources again and update the date.
- **After research worth retaining**, write the conclusion into a page (update an
  existing one rather than adding a near duplicate), in the same PR as the work;
  give it its own section in the PR description so the human can skip it. Link
  between pages instead of repeating.
- External knowledge only: about things outside the repo. Facts about the repo itself
  can be read from the code, or belong in `docs/`, where the human reads them.
- `sources` takes any URI. A local one (Zotero, a book on disk) also gets a citation a
  person can read, since it won't open on another machine; no private local paths in a
  public workshop. In a public workshop, `raw/` holds short excerpts, never whole
  articles by others. A dead link: try the Wayback Machine first.
- `raw/` files are never edited and may be deleted: when a project ends, delete those
  no retained page, including archived pages, cites any more, and tidy the pages the
  project used (merge duplicates, split oversized ones, drop stale ones).
- Another workshop's llm-wiki: run the index script with its `llm-wiki/` path.
