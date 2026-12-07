---
name: cashpw-doc-retrospective
description: >-
  Collaborates with the user step by step (mining the issue tree and prior docs
  for evidence-backed proposals, then iterating section by section) to draft a
  Retrospective following ~/.config/ai/doc-templates/retrospective.md. Use when
  closing out a project and comparing outcomes against plan. Don't use for doc
  reviews (cashpw-doc-review) or prose editing (cashpw-edit).
---

# Project retrospective drafting

Collaborate with the Human Lead to draft a 1-2 page Retrospective. Mine the root
project issue tree and prior project documents first to generate evidence-backed
section proposals, then walk through and refine the Retrospective section by
section.

## Template and guides

Read the canonical template at `~/.config/ai/doc-templates/retrospective.md`,
`~/.config/ai/prompts/writing/docs.md`, and
`~/.config/ai/prompts/writing/non-technical.md` via `read_file` before asking
questions or drafting content.

-   Keep the template's metadata header and exact sections
    (`## 1. Summary & Results`, `## 2. Design vs. What We Actually Built`,
    `## 3. Timeline, Estimates & Bug Cleanup`, `## 4. Lessons & Follow-Ups`) as
    the document structure.
-   Follow the issue-mining guardrails in the template's opening blockquote and
    section prompts, and omit all `>` prompt blockquotes from the drafted
    output.

## Subagent research

-   Deploy focused parallel subagents (staying within the 10-process concurrency
    cap) using `TypeName: "self"` and `Model: "inherit"` with a descriptive
    `Role` such as `"Reader"` or `"Critic"` to fetch the root project issue,
    child milestone and task issues, any linked tracking list, linked change
    descriptions, and prior documents (Problem Statement, Solution Alternatives,
    Design Document, and Project Plan).
-   Skip third-party subagent personas (`architect`, `reviewer`, `planner`)
    because their sandboxes lack `write_file` access to `scratch/`.

## Collaboration rules

-   Run subagent issue-mining across the project issue tree and prior documents
    first to prepare grounded draft material, then present and refine one
    top-level section at a time (Metadata & Section 1, Section 2, Section 3,
    Section 4).
-   Wait for explicit Human Lead approval before writing to or modifying the
    target Markdown file or closing or updating tracker issues.
-   Highlight missing production metrics, actual SWE-week effort, or reasons for
    scope cuts clearly with `<TODO: ...>` or `[NEEDS HUMAN INPUT: ...]` and ask
    the Human Lead instead of guessing.

## Constraints

### Timeline reconstruction and signal

-   Reconstruct each milestone's `Actual Window (Start - Close)` from when
    active work began (first code change or status update, since milestone
    issues are often batch-created at plan approval) to when the milestone
    closed (using the retrospective date for the Closeout milestone).
-   Factor in the Project Plan's staffing and blackout assumptions or ask the
    Human Lead to confirm actual SWE-weeks instead of assuming elapsed calendar
    weeks equal Actual Effort.
-   Instruct mining subagents to focus on milestone summary comments, notes on
    design divergences, and rollbacks rather than reading every minor lint or
    test change.
-   Follow `~/.config/ai/prompts/writing/docs.md` and
    `~/.config/ai/prompts/writing/non-technical.md` throughout the draft.

### Requirements grading and issue hygiene

-   Evaluate goals, target metrics, and SLO or quota constraints in Section 1.2
    (Did We Solve the Problem?) against the Problem Statement as updated by the
    approved Design Document, inserting `<TODO>` placeholders when production
    dashboard actuals are missing from the issue tree.
-   Surface all still-open child milestone or task issues in Section 3.2
    (Incomplete Work & Bug Hygiene) and Section 4.3 (Remaining Follow-Up Bugs)
    so the Human Lead can decide which to mark `Obsolete` and which to track as
    follow-up issues after closeout (such as post-soak flag or dead-code
    deletion).

## Execution steps

1.  Acknowledge these instructions and read
    `~/.config/ai/doc-templates/retrospective.md`,
    `~/.config/ai/prompts/writing/docs.md`, and
    `~/.config/ai/prompts/writing/non-technical.md` via `read_file` without
    writing or editing any target files yet.
2.  Ask the Human Lead for any missing initial inputs (skip asking for items
    already provided inline):
    -   Root project issue and any optional tracking list.
    -   Paths or links to prior project documents (Problem Statement, Solution
        Alternatives, Design Document, and Project Plan).
    -   Target output file path.
    -   Headline production outcomes or lessons to highlight.
3.  Deploy parallel `Reader` subagents (`TypeName: "self"`, `Model: "inherit"`)
    to mine the issue tree, read the prior project docs, reconstruct milestone
    windows, identify design vs. as-built deltas, and list still-open child
    issues.
4.  Present the mined draft for Metadata and Section 1 (Summary & Results) along
    with `<TODO>` metric questions and `TypeName: "self"` (`Role: "Critic"`,
    `Model: "inherit"`) critiques against `retrospective.md`, `writing/docs.md`,
    and `writing/non-technical.md`, then iterate until Section 1 is approved.
5.  Repeat the present, critique, and iterate loop sequentially for Section 2
    (Design vs. What We Actually Built), Section 3 (Timeline, Estimates & Bug
    Cleanup, including the list of open child issues to clean up), and Section 4
    (Lessons & Follow-Ups).
6.  Run `cashpw-edit` (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/docs.md` and
    `~/.config/ai/prompts/writing/non-technical.md` before committing a complete
    draft.
7.  Write to the target Markdown file or update tracker issues only when the
    Human Lead explicitly authorizes committing a section or the full document.
