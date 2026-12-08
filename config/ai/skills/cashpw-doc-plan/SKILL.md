---
name: cashpw-doc-plan
description: >-
  Aligns on milestone slicing and capacity upfront, then batch-drafts a
  milestone-level Project Plan with P50-P90 bounded estimates following
  ~/.config/ai/doc-templates/project-plan.md with a clean-session source check.
  Use when drafting a bounded milestone plan. Don't use for doc reviews
  (cashpw-doc-review) or prose editing (cashpw-edit).
---

# Project plan drafting

Draft a 1-2 page Project Plan giving managers, stakeholders, and implementers a
bounded milestone timeline (4-6 SWE-week milestones delivering standalone
value), a workstream breakdown, and pre-agreed de-scoping levers. Align on
milestone slicing and staffing inputs upfront, batch-draft the full document to
`scratch/` in one pass, and run a clean-session check before human review.

## Template and guides

Read `~/.config/ai/doc-templates/project-plan.md`,
`~/.config/ai/prompts/writing/non-technical.md`, and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting.

-   Keep the metadata header (including `Project Hub: [README.md](README.md)` on
    multi-change projects) and exact section headings
    (`## 1. Context & Capacity Assumptions`,
    `## 2. Milestone Timeline & Bounded Estimates`,
    `## 3. Milestone Breakdowns`,
    `## 4. External Dependencies, Schedule Risks & De-Scoping Levers`).
-   Apply the estimation rules in the template's `>` blockquotes and omit those
    blockquotes from the drafted output.

## Subagent research and evidence

-   Run focused parallel `Reader` subagents (typically up to 5; stay within the
    10-process cap) using `TypeName: "self"` and `Model: "inherit"` to inspect
    the Design Document and target packages, gauge complexity and review or
    migration bottlenecks, and verify external dependencies or quota lead times.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Check dependency, rollout, and codebase scope claims against raw sources
    (code, configs, tracker state) rather than summaries alone.

## Collaboration and pacing

-   Stop after the Alignment Brief (Step 4) for Human Lead approval on milestone
    slicing, capacity inputs, and calendar assumptions before drafting.
-   Draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    once aligned:
    -   Switch to section-by-section pacing only when the Human Lead explicitly
        requests it.
-   Write to the target Markdown file or create milestone or task tickets only
    after explicit Human Lead approval.
-   Ask upfront or insert `[NEEDS HUMAN INPUT: ...]` for staffing allocations,
    PTO or freeze windows, and partner dates instead of guessing.

## Constraints

-   Follow `~/.config/ai/prompts/writing/non-technical.md` and
    `~/.config/ai/prompts/writing/docs.md` so workstreams stay in plain English
    and free of internal symbol dumps.
-   Keep breakdowns 1-2 levels above individual tasks or changes (2-4
    workstreams per milestone).
-   Leave milestone issue links as `*(Bug: TBD after approval)*` during drafting
    to avoid tracker churn before estimates are approved.
-   Express every workstream, milestone effort, and calendar window as a P50
    (likely) to P90 (high-confidence) range rather than single-point numbers,
    accounting for on-call load, review latency, quota lead times, and rollout
    soak.
-   Include a dedicated closeout milestone covering 100% production ramp,
    invalidated evergreen docs from Design Document Section 5 (when triggered),
    the project retrospective, and tracked follow-up issues for post-soak flag
    or dead-code deletion.
-   Keep milestone IDs (`M1`, `M2`, ...) and effort or calendar bounds identical
    across Section 2.1, Section 3, and Section 4.1.
-   Explain critical paths and parallel workstreams in plain prose and omit
    diagrams by default; ask first with a brief reason only when a diagram
    materially clarifies complex dependencies.
-   Remind the Human Lead to link the plan from the project hub `README.md` (or
    `Overview` tab in rich-text docs) and root tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/project-plan.md`,
    `~/.config/ai/prompts/writing/non-technical.md`, and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without modifying
    target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   Paths or links to the project hub (`README.md` or `Overview` tab),
        Design Document, and Problem Statement.
    -   Target output path and root tracking issue.
    -   Assigned SWE headcount, effective allocation, and known calendar
        blackouts or freezes.
    -   Specific questions to guide research.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to inspect raw sources for Design Document components,
    rollout mechanics, and partner dependencies.
4.  Present a concise Alignment Brief in chat proposing candidate milestone
    slicing (`M1`..`Mn`), rough critical path, and any missing capacity inputs;
    wait for approval before drafting.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass,
    marking unknown dates or allocations with `[NEEDS HUMAN INPUT: ...]`.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) to verify dependency claims against
    raw sources rather than summaries, confirm milestone ID and P50-P90
    consistency, check that closeout and de-scoping levers are present, and flag
    cross-section repetition qualitatively (output zero findings if clean).
7.  Patch real defects in the scratch draft, run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/non-technical.md` and
    `~/.config/ai/prompts/writing/docs.md`, and present the draft plus open
    `[NEEDS HUMAN INPUT: ...]` items for Human Lead review.
8.  Write to the target Markdown file only on explicit approval.
