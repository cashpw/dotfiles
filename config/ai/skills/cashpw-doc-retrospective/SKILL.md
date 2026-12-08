---
name: cashpw-doc-retrospective
description: >-
  Mines the issue tree and prior docs for evidence-backed findings, aligns on
  key outcomes upfront, then batch-drafts a Retrospective following
  ~/.config/ai/doc-templates/retrospective.md with a clean-session source check.
  Use when closing out a project and comparing outcomes against plan. Don't use
  for doc reviews (cashpw-doc-review) or prose editing (cashpw-edit).
---

# Project retrospective drafting

Draft a 1-2 page Retrospective comparing shipped outcomes and actual timelines
against the original plan. Mine the root project issue tree and prior documents
first, align on headline findings and missing metrics in chat, batch-draft the
full document to `scratch/` in one pass, and run a clean-session source check
before human review.

## Template and guides

Read `~/.config/ai/doc-templates/retrospective.md`,
`~/.config/ai/prompts/writing/docs.md`, and
`~/.config/ai/prompts/writing/non-technical.md` via `read_file` before asking
questions or drafting.

-   Keep the metadata header (including `Project Hub: [README.md](README.md)` on
    multi-change projects) and exact section headings
    (`## 1. Summary & Results`, `## 2. Design vs. What We Actually Built`,
    `## 3. Timeline, Estimates & Bug Cleanup`, `## 4. Lessons & Follow-Ups`).
-   Follow the issue-mining guardrails in the template's opening blockquote and
    omit all `>` blockquotes from the drafted output.

## Subagent research and evidence

-   Run focused parallel `Reader` subagents (staying within the 10-process cap)
    using `TypeName: "self"` and `Model: "inherit"` to fetch the root project
    issue, child milestone and task issues, any linked tracking list, key change
    descriptions, and prior docs (Problem Statement, Solution Alternatives,
    Design Document, Project Plan).
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Verify shipped divergences, status, and dates against primary records
    (submitted changes, live code/docs, issue state) rather than trusting
    earlier plans or status summaries alone.

## Collaboration and pacing

-   Stop after the Alignment Brief (Step 4) for Human Lead confirmation of
    headline outcomes, design divergences, and missing actuals before drafting.
-   Draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    once aligned:
    -   Switch to section-by-section pacing only when the Human Lead explicitly
        requests it.
-   Write to the target Markdown file or update tracker issues only after
    explicit Human Lead approval.
-   Mark missing production metrics, actual SWE-week effort, or reasons for
    scope cuts with `[NEEDS HUMAN INPUT: ...]` instead of guessing.

## Constraints

-   Reconstruct each milestone's `Actual Window (Start - Close)` from when
    active work began (first code change or status update, since milestone
    issues are often batch-created at plan approval) to completion (using the
    retrospective date for Closeout).
-   Factor in the Project Plan's staffing and blackout assumptions or ask the
    Human Lead for actual SWE-weeks instead of equating elapsed calendar weeks
    with Actual Effort.
-   Focus mining subagents on milestone summary comments, design divergences,
    and rollbacks rather than every minor lint or test change.
-   Follow `~/.config/ai/prompts/writing/docs.md` and
    `~/.config/ai/prompts/writing/non-technical.md` throughout the draft.
-   Grade goals, metrics, and SLO or quota constraints in Section 1.2 against
    the Problem Statement as updated by the approved Design Document.
-   Surface every still-open child milestone or task issue in Sections 3.2 and
    4.3 so the Human Lead can decide what to mark `Obsolete` versus track after
    closeout (such as post-soak flag or dead-code deletion).
-   Remind the Human Lead to link the Retrospective from the project hub
    `README.md` (or `Overview` tab in rich-text docs) and root tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/retrospective.md`,
    `~/.config/ai/prompts/writing/docs.md`, and
    `~/.config/ai/prompts/writing/non-technical.md` via `read_file` without
    modifying target files.
2.  Ask only for missing initial inputs (skip items already provided inline):
    -   Root project issue and any optional tracking list.
    -   Paths or links to the project hub (`README.md` or `Overview` tab) and
        prior project documents.
    -   Target output file path and headline production outcomes or lessons to
        highlight.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to mine primary records, reconstruct milestone windows,
    spot divergences between design and shipped code, and collect still-open
    child issues.
4.  Present a concise Alignment Brief in chat summarizing reconstructed windows,
    key divergences, open child issues, and missing metric or effort questions;
    wait for approval before drafting.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass,
    marking missing metrics or effort with `[NEEDS HUMAN INPUT: ...]`.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) to verify dates, divergences, and open
    issue states against primary records rather than summaries, confirm
    permanent codebase doc updates are checked, and flag cross-section
    repetition qualitatively (output zero findings if clean).
7.  Patch real defects in the scratch draft, run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/docs.md` and
    `~/.config/ai/prompts/writing/non-technical.md`, and present the draft plus
    open `[NEEDS HUMAN INPUT: ...]` items for Human Lead review.
8.  Write to the target Markdown file or update tracker issues only on explicit
    approval.
