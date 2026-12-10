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

Draft a concise Project plan giving managers, stakeholders, and implementers a
bounded milestone timeline, a high-level workstream breakdown, and pre-agreed
de-scoping levers. Align on milestone slicing and staffing inputs upfront,
batch-draft the full document to `scratch/` in one pass, and run a clean-session
check before human review.

## Template and guides

Read `~/.config/ai/doc-templates/project-plan.md`,
`~/.config/ai/prompts/writing/non-technical.md`, and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting.

-   Treat the template as the canonical source for metadata, section structure,
    milestone sizing, P50-P90 estimation rules, closeout scope, and de-scoping
    levers.
-   Apply the estimation rules in the template's `>` blockquotes and omit those
    blockquotes from the drafted output.

## Research and collaboration

-   Run focused parallel `Reader` subagents (staying within the 10-process cap)
    using `TypeName: "self"` and `Model: "inherit"` to inspect the Design
    document and raw sources (code, configs, issue tracker state) for rollout
    mechanics, review or migration bottlenecks, and external dependencies or
    quota lead times.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Stop after the Alignment Brief (Step 4) for Human Lead approval on milestone
    slicing, capacity inputs, and calendar assumptions before drafting, then
    batch-draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    (switch to section-by-section pacing only when the Human Lead explicitly
    requests it).
-   Ask upfront or insert `[NEEDS HUMAN INPUT: ...]` for staffing allocations,
    PTO or freeze windows, and partner dates instead of guessing.
-   Write to the target Markdown file or create milestone or task tickets only
    after explicit Human Lead approval, and remind the Human Lead to link the
    plan from the project hub (`README.md` or rich-text `Overview` tab) and root
    tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/project-plan.md`,
    `~/.config/ai/prompts/writing/non-technical.md`, and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without modifying
    target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   Paths or links to the project hub (`README.md` or `Overview` tab),
        Design document, and Problem statement.
    -   Target output path and root tracking issue.
    -   Assigned SWE headcount, effective allocation, and known calendar
        blackouts or freezes.
    -   Specific questions to guide research.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to inspect raw sources for Design document components,
    rollout mechanics, and partner dependencies.
4.  Present a concise Alignment Brief in chat proposing candidate milestone
    slicing (`M1`..`Mn`), rough critical path, and any missing capacity inputs;
    wait for approval before drafting.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    following the template and writing guides, marking unknown dates or
    allocations with `[NEEDS HUMAN INPUT: ...]`. Run
    `lint_prose --profile=human-doc` on the scratch draft and fix deterministic
    findings before dispatching the critic.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) passing the draft, template, and
    writing guides to verify dependency claims against raw sources, check
    milestone ID and P50-P90 consistency across sections, enforce template
    rules, and flag cross-section repetition qualitatively (output zero findings
    if clean).
7.  Patch real defects in the scratch draft, run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/non-technical.md` and
    `~/.config/ai/prompts/writing/docs.md`, and present the draft plus open
    `[NEEDS HUMAN INPUT: ...]` items for Human Lead review.
8.  Write to the target Markdown file only on explicit approval.
