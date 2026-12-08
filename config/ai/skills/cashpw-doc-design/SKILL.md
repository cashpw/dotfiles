---
name: cashpw-doc-design
description: >-
  Aligns on direction and architectural touchpoints upfront, then batch-drafts
  a self-contained Senior/Staff-grade Design Document following
  ~/.config/ai/doc-templates/design.md with a fresh critic pass against raw
  sources. Use when authoring a human design doc (0.5-2 pages for focused features
  or 2-4 pages for multi-milestone designs). Don't use for AI working specs
  (ai-spec.md), doc reviews (cashpw-doc-review), or prose editing (cashpw-edit).
---

# Design document drafting

Draft a self-contained Senior/Staff-grade Design Document ("propose and defend")
so a cold engineer or tech lead can evaluate architectural soundness, ownership,
data flow, reuse, trade-offs, failure modes, and rollout safety. Align on
direction and touchpoints upfront in chat, batch-draft the full document to
`scratch/` in one pass, and run a clean-session source check before human
review. Keep internal AI working specs in a separate `ai-spec.md`, never here.

## Template and guides

Read `~/.config/ai/doc-templates/design.md` and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting.

-   Keep the five-section core outline (`## 1. Proposal & Decision`,
    `## 2. Architecture` with `2.1`-`2.3`,
    `## 3. Open Decisions & Accepted Trade-Offs`,
    `## 4. Test Strategy & Local Fluency Precedents`, and
    `## 5. Surface-Specific Design Checks`).
-   Target 0.5-2 pages for focused features (1-5 changes) and 2-4 pages for
    multi-milestone or cross-team designs.
-   Populate `## 5. Surface-Specific Design Checks` strictly from triggered
    `T1`-`T8` touchpoints; delete `## 5` entirely whenever no `###` subsections
    populate it and leave zero `"N/A"` placeholders.
-   Delete all `>` prompt blockquotes and the removable Touchpoint Trigger
    Matrix block before sharing.

## Subagent research and evidence

-   Run focused parallel `Reader` subagents (typically up to 5; stay within the
    10-process cap) using `TypeName: "self"` and `Model: "inherit"` to inspect
    packages, callers, existing helpers to reuse, boundary contracts, and recent
    rollbacks.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Ground technical claims in raw sources (implementation code, schemas,
    configs, tests, and revision history) rather than trusting comments,
    docstrings, or prior summaries alone.

## Collaboration and pacing

-   Stop after the Alignment Brief (Step 4) for Human Lead approval before
    drafting; avoid dumping a full design doc before direction and touchpoints
    are settled.
-   Draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    once aligned:
    -   Switch to section-by-section pacing only when the Human Lead explicitly
        requests it for an unusually contested document.
-   Write to or modify the target Markdown file only after explicit Human Lead
    approval.
-   Insert `[NEEDS HUMAN INPUT: ...]` wherever research cannot verify a
    behavior, quota, or subjective choice instead of guessing.

## Constraints

### Distillation, roles, and separation of audiences

-   Follow `~/.config/ai/prompts/writing/docs.md` to lead with plain roles,
    boundaries, and failure modes; keep backticks to copy-paste tokens, pairwise
    disambiguation, or 1-2 primary boundary anchors.
-   Keep Section 1 on Page 1 with 3-5 sentences of essential background, a
    qualitative `Objective:` free of solution mechanisms, a concrete `Decision:`
    in plain roles, and plausible `Non-goals:`.
-   Include a compact 2-3 option table in Section 1 (with a minimalist or
    extend-existing option and Status Quo when relevant), or a 1-paragraph
    summary linking `alternatives.md` when direction is already settled.
-   Separate static contracts (`2.1 Data Structures & Schemas`) from runtime
    flow and side effects including fast-path or early-return skips
    (`2.2 Data Flow & Mutation Boundaries`), and list concrete reuse,
    consolidation, or deletion targets (`2.3`).
-   Move exhaustive file manifests, secondary structs, build-target wiring, and
    execution scripts out of human prose into a linked appendix or a separate
    `ai-spec.md`.
-   Keep citations one-way: never link `ai-spec.md` from a human Design
    Document; link it only from a bottom `## For agents` section in the project
    hub `README.md` (or keep it in a separate document when using tabbed
    rich-text docs).

### Touchpoint triage and throwaway spikes

-   Treat `T1`-`T7` in `design.md` as starting points and always run `T8`
    (inspect touched packages' agent instructions, repo docs, and recent
    rollbacks) to catch subsystem-local hazards outside `T1`-`T7`.
-   Classify every touchpoint (`T1`-`T8`) in the Step 4 Alignment Brief as:
    -   `TRIGGERED`: include its matching `###` subsection in Section 5 (or
        inline in Section 2.2 for `T8`).
    -   `SKIPPED`: state a 1-line falsifiable verified fact explaining why it
        does not apply; replace unverified skip words (for example:
        `"negligible"`, `"minimal"`, `"trivial"`) with measured bounds or
        checked facts.
    -   `SPIKE NEEDED`: run a short time-boxed throwaway spike (default 30-60
        minutes) in an isolated `branch` or `share` workspace before locking
        Section 2.
-   Discard throwaway spike code once finished and copy only verified seams,
    constraints, and measurements into the draft.
-   Tag any triggered measurement intentionally deferred to a named milestone
    with `[UNVERIFIED: measure via <command> before <milestone>]`.

### Candor and presentation

-   Present only realistic alternatives a smart engineer would advocate for,
    admit downsides and blunt v1 deferrals candidly, and pair incurred technical
    debt with a tracking issue.
-   Omit common scope-creep sections (for example: nice-to-have wishlists,
    speculative runtime knobs without a rollout or experiment justification,
    newly unlocked work, and boilerplate documentation checklists).
-   Omit Mermaid, DOT, and ASCII diagrams by default; ask first with a brief
    reason only when a diagram materially clarifies complex boundaries or state
    flow.
-   Include `Project Hub: [README.md](README.md)` in the header on multi-change
    projects and link repo paths and prior docs rather than re-explaining
    standard infrastructure.

## Execution steps

1.  Read `~/.config/ai/doc-templates/design.md` and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without modifying
    target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   Paths or links to the project hub (`README.md` or rich-text `Overview`
        tab), Problem Statement, and Solution Alternatives.
    -   Target output file path and root tracking issue.
    -   Specific technical questions or suspected risks to inspect first.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to inspect raw sources for callers, boundary contracts,
    reuse candidates, fluent local test exemplars, and `T8` local invariants
    (agent instructions, repo docs, recent rollbacks).
4.  Present a concise Alignment Brief in chat (and save the `T1`-`T8` triage
    table to `<appDataDir>/brain/<conversation-id>/scratch/<slug>-triage.md`)
    covering 1-3 ranked options (if direction is not yet settled), target length
    tier (focused vs. multi-milestone), candidate reuse targets, and the
    `T1`-`T8` Touchpoint Triage; wait for Human Lead approval before running any
    spike or drafting.
    -   If a spike is approved, run it in an isolated workspace, discard its
        code afterward, and update the triage record with verified seams and
        measurements before Step 5.
5.  Batch-draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass,
    stripping prompt blockquotes and the matrix block, and marking unverified
    items with `[NEEDS HUMAN INPUT: ...]` or `[UNVERIFIED: ...]`.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) passing both `scratch/<slug>-draft.md`
    and `scratch/<slug>-triage.md` to verify claims against raw sources rather
    than comments or docstrings, audit `T1`-`T8` independently for silent
    omissions or unverified `SKIPPED` facts, challenge speculative scope or
    missing reuse, and flag cross-section repetition qualitatively (output zero
    findings if clean).
7.  Patch real defects in the scratch draft, run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/docs.md`, and present the draft plus open
    `[NEEDS HUMAN INPUT: ...]` and deferred `[UNVERIFIED: ...]` items for Human
    Lead review.
8.  Write to the target Markdown file only on explicit approval, and remind the
    Human Lead to link it from the project hub `README.md` (or `Overview` tab in
    rich-text docs) and root tracking issue.
