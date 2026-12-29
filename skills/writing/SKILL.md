---
name: writing
description: Use before drafting or reviewing substantive prose—research reports, design docs, incident analyses, custom tutorials, long-form articles, or books. Covers document structure by purpose, plain Chinese/technical prose, evidence and chart rigor, body/appendix layering, sample calibration, and the editorial review checklist.
---

# Writing Standards

Apply this skill when drafting or reviewing substantive documents across any repository or channel (research reports, design docs, incident analyses, tutorials, long-form articles, or books). Repo- or channel-specific guides (such as workshop conventions, daily-briefing templates, platform markup rules, or tutorial anchor conventions) still govern their own formatting and take precedence where they differ.

Read [references/examples.md](references/examples.md) when drafting substantive Chinese prose or performing an editorial review for concrete before/after contrasts.

## Choose structure by purpose

Choose structure by the reader's goal, not by publishing channel:

- **Decision & analysis docs** (research reports, design docs, incident analyses): **conclusion first**. Put context, core conclusions, comparisons, and tradeoffs in the body.
- **Learning & long-form docs** (tutorials, textbooks, essays, books): **start from a real problem, concrete input, or contradiction**, then walk through the reasoning step by step to the general mechanism. An optional 1–2 line chapter TL;DR with section links may aid scanning, without turning the body into a dry executive summary.

## Reader profile and prose

Write for a reader with a systems-engineering background who handles high-density abstraction, formal reasoning, code, and math well. Do not dilute explanations into chatty prose; when crossing into an unfamiliar domain—including specialized technical subfields (such as PL/compilers, graphics pipelines, or Lisp/Smalltalk ecosystems) as well as non-engineering domains (such as education history, business workflows, or game rules)—smooth over the background and rules in a sentence or two.

- **Plain, natural sentences.** Avoid translationese—stacked abstract nouns, nested pre-nominal modifiers, and calqued English clauses. When explaining a mechanism or writing learning/long-form prose, lead with concrete cases, code, or numbers before stating a general pattern.
- **No narrative clutter.** Skip fictional skits, author interjections ("I like…", "next we will…"), emotional adjectives, and clickbait or suspense titles. Use direct titles that state the question or mechanism.
- **Unpack the reasoning.** Do not jump straight to abstract labels that force the reader to reverse-engineer the inference; show the intermediate step clearly.
- **Term discipline.** Keep one meaning per term within a sentence. When an upstream project uses its own name for a standard concept, keep the upstream name and note the standard concept on first mention. In Chinese prose, keep established natural Chinese terms (such as "编译器" or "线程"); otherwise, for terms from unfamiliar subfields or without natural Chinese equivalents, keep the original English term and explain what it does in plain words on first mention instead of forcing stiff Chinese translations or opaque jargon stacks.

## Evidence, definitions, and charts

- **Traceable numbers.** Every number must trace to source code, data files, tables, or primary sources. Any claimed threshold or inflection point ("拐点"/"分界点") must name the governing parameter or mechanism rather than eyeballing a plot.
- **Explicit definitions and units.** Spell out easily confused concepts and unit/denominator conventions in the body (for example, physical storage pages/blocks vs. logical compressed blocks, decimal `MB/s` vs. binary `MiB/s`, `GB` vs. `GiB`, or what "total" includes).
- **Three-tier confidence.** Separate **verified facts** (已核实), **cited claims** (有资料), and **inferences** (推测). Mark inferences explicitly and list them under open or unverified items; absence of evidence does not mean ruled out ("无证据不等于已排除"). Include source links and verification dates for time-sensitive claims.
- **Explain counterintuitive plots.** When a chart contradicts intuition, check the data, plotting script, and underlying mechanism first, and explain the cause in the body rather than leaving the reader to guess.
- **Charts, tables, and honest axes.** Prefer charts (bar, stacked, dual-axis) for numerical comparisons; keep body tables for qualitative comparisons. Combine linearly related or same-dimension series into one chart instead of scattering small plots. On dual Y-axis charts, align left and right scales strictly when the two series share a fixed conversion ratio; for unrelated dimensions without a fixed ratio, prefer separate subplots sharing the X-axis. Keep axis limits restrained (for example, cap normalized single-core CPU utilization at `1.0`, or `100%`) instead of truncating the Y-axis to exaggerate small differences.
- **Body/appendix layering.** Keep the body focused on decision-turning steps; move raw detail tables, stack traces, play-by-play logs, full parameters, and intermediate calculations to an appendix (collapsed where supported) or `exp/` rather than deleting them or dumping them into body prose.
- **Revise in place.** When new evidence overturns an earlier conclusion, delete or replace the outdated claim directly instead of stacking caveats on top.

## Anti-rework gates and editorial review

- **Research before locking an outline.** Use primary sources and counterexamples to test the thesis first, and allow evidence to overturn the initial outline instead of filling a preset outline with supporting quotes.
- **Human sample calibration.** For a new topic or uncalibrated style in a book, multi-chapter series, or standalone long-form article, include a sample-calibration pause in the upfront plan: stop after initial primary-source research and 1–2 representative sample chapters (~3,000–8,000 Chinese characters; or one core section for a standalone long article) for the human to confirm direction, depth, and voice before expanding the rest (unless the human explicitly skips calibration).
- **Propagate to delegated writers and reviewers.** Include this skill (and any calibrated sample) in writer briefs, and include the editorial checklist below in independent review briefs.

### Editorial review checklist

Factual checks and blind exercises only verify correctness; models tolerate stiff prose and scope drift well. When running an independent review of substantive prose, require the reviewer to read at least 2–3 representative paragraphs per section or chapter and classify findings (`Blocker` / `Deferrable` / `Low-impact`) across five checks:

1. **Language naturalness**: translationese, stiff literal Chinese translations of English technical terms, replacing established natural Chinese terms with unnecessary English, unexplained unfamiliar technical terms on first mention, stacked abstract nouns or opaque jargon, nested modifiers, or abstract definitions before concrete examples.
2. **Narrative noise**: fictional skits, author interjections, emotional modifiers, suspense titles, or decorative metaphors.
3. **Density and layering**: play-by-play logs, raw dumps, or verbose prose where a chart, table, short snippet, or appendix/`exp/` belongs.
4. **Depth and focus**: skipped reasoning steps, shallow mechanism analysis, or drift away from the document's core question.
5. **Evidence and chart rigor**: untraceable numbers, unstated unit/scope definitions, truncated or misaligned axes, unexplained counterintuitive plots, or unmarked inferences.
