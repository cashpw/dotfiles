---
name: cashpw-doc-problem
description: >-
  Aligns on verified problem scope and baseline evidence upfront, then
  batch-drafts a concise Problem Statement following
  ~/.config/ai/doc-templates/problem-statement.md with a clean-session source
  check. Use when framing a problem and measurable success criteria before
  proposing solutions. Don't use for architectural options
  (cashpw-doc-alternatives), doc reviews (cashpw-doc-review), or prose editing
  (cashpw-edit).
---

# Problem statement drafting

Draft a one-page (~500-word) Problem Statement that aligns stakeholders on what
is broken, why it matters now, and what measurable outcome defines success.
Gather raw-source evidence and align on scope upfront, batch-draft the full doc
to `scratch/` in one pass, and run a clean-session critic pass before human
review.

## Template and guides

Read `~/.config/ai/doc-templates/problem-statement.md` and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting.

-   Keep the metadata header (including `Project Hub: [README.md](README.md)` on
    multi-change projects) and exact section headings (`## 1. Problem Summary`,
    `## 2. Significance`, `## 3. Solution Requirements`).
-   Follow the `>` blockquotes as starting prompts and omit them from the
    drafted output.

## Subagent research and evidence

-   Run focused parallel `Reader` subagents (typically up to 5; stay within the
    10-process cap) using `TypeName: "self"` and `Model: "inherit"` to inspect
    code paths, issue trackers, postmortems, and dashboards or queries measuring
    the current baseline.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Verify claims against raw sources (live code, metrics, incidents, and issue
    records) rather than trusting secondhand summaries alone.

## Collaboration and pacing

-   Stop after the Alignment Brief (Step 4) for Human Lead approval before
    drafting.
-   Draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    once aligned:
    -   Switch to section-by-section pacing only when the Human Lead explicitly
        requests it.
-   Write to or modify the target Markdown file only after explicit Human Lead
    approval.
-   Insert `[NEEDS HUMAN INPUT: ...]` whenever research cannot locate a metric,
    quota, or SLO target instead of guessing.

## Constraints

-   Follow `~/.config/ai/prompts/writing/docs.md` for plain roles before code
    names and plain unbolded bullets, keeping the doc to roughly one page (~500
    words).
-   Describe what is broken and the required observable outcomes without
    prescribing internal code changes or architectures (save technical options
    for `alternatives.md`).
-   Link every claim about reach, toil, or degradation to concrete evidence
    (issues, postmortems, dashboards, or code paths).
-   Verify in Section 3.1 (Definition of Done) that a query or dashboard
    measures `baseline X` today:
    -   State that Milestone 1 of the Project Plan must add instrumentation
        before locking `target Y` when `baseline X` is not yet measured.
-   Remind the Human Lead to link the Problem Statement from the project hub
    `README.md` (or `Overview` tab in rich-text docs) and root tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/problem-statement.md` and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without modifying
    target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   The problem area.
    -   Project hub path (`README.md` or `Overview` tab), target output path,
        and root tracking issue.
    -   Specific questions to guide research.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to gather raw-source evidence across the codebase, issue
    tracker, postmortems, and baseline metrics.
4.  Present a concise Alignment Brief in chat (problem boundary, non-scope,
    verified baseline evidence or missing `baseline X`, and open questions) and
    wait for approval before drafting.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass,
    using `[NEEDS HUMAN INPUT: ...]` for missing metrics or decisions.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) to verify claims against raw sources
    rather than secondhand summaries, catch leaked technical solutions or
    unverified baselines, and flag cross-section repetition qualitatively
    (output zero findings if clean).
7.  Patch real defects in the scratch draft, run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/docs.md`, and present the draft plus open
    `[NEEDS HUMAN INPUT: ...]` items for Human Lead review.
8.  Write to the target Markdown file only on explicit approval.
