---
name: cashpw-doc-design
description: >-
  Aligns on direction and architectural touchpoints upfront, then batch-drafts
  a self-contained Senior/Staff-grade Design document following
  ~/.config/ai/doc-templates/design.org with a fresh critic pass against raw
  sources. Use when authoring a human design doc. Don't use for AI working specs
  (ai-spec.org) or doc reviews (cashpw-doc-review).
---

# Design document drafting

Draft a self-contained Senior/Staff-grade Design document ("propose and defend")
so a cold engineer or tech lead can evaluate architectural soundness, ownership,
data flow, reuse, trade-offs, failure modes, and rollout safety. Align on
direction and touchpoints upfront in chat, batch-draft the full document to
`scratch/` in one pass, and run a clean-session source check before human
review. Keep internal AI working specs in a separate `ai-spec.org`, never here.

## Template and guides

Read `~/.config/ai/doc-templates/design.org` and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting.

-   Treat `design.org` and `writing/docs.md` as the canonical sources for
    metadata, Org-mode syntax, document outline, high-to-low detail ordering,
    big-picture reuse granularity, one-way `ai-spec.org` citations, and the
    `T1`-`T8` touchpoint checklist.
-   Keep and tailor the template's `#+begin_quote` scope banner below the
    `#+begin_docmeta` block in the drafted output, and delete all
    `#+begin_comment` ... `#+end_comment` instruction blocks and the removable
    touchpoint checklist block before sharing.

## Research, touchpoint triage, and collaboration

-   Run focused parallel `Reader` subagents (staying within the 10-process cap)
    using `TypeName: "self"` and `Model: "inherit"` to inspect raw sources
    (implementation code, schemas, configs, tests, downstream consumer
    invariants, major reusable subsystems or classes, local fluent test
    exemplars, and `T8` local invariants from package agent instructions, repo
    docs, and recent rollbacks) rather than trusting comments, docstrings, or
    summaries alone.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Stop after the Alignment Brief (Step 4) for Human Lead approval before
    spiking or drafting; avoid dumping a full design doc before direction and
    touchpoints are settled.
-   Record the `T1`-`T8` triage verdicts (`TRIGGERED`, `SKIPPED` with a
    single-sentence falsifiable verified fact, or `SPIKE NEEDED`) in
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-triage.md` during Step
    4 so the Step 6 critic can audit them independently:
    -   Run any approved throwaway spike in an isolated `branch` or `share`
        workspace, discard its code afterward, and update the triage record with
        verified seams, constraints, and measurements before drafting.
-   Batch-draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.org` in one pass
    once aligned (switch to section-by-section pacing only when the Human Lead
    explicitly requests it for an unusually contested document).
-   Insert `[NEEDS HUMAN INPUT: ...]` wherever research cannot verify a
    behavior, quota, or subjective choice instead of guessing, and use the
    template's `[UNVERIFIED: ...]` tag for intentionally deferred triggered
    measurements.
-   Write to or modify the target Org file only after explicit Human Lead
    approval, and remind the Human Lead to link it from the project hub
    (`overview.org` or rich-text `Overview` tab) and root tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/design.org` and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without modifying
    target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   Paths or links to the project hub (`overview.org` or rich-text
        `Overview` tab), Background (if present), Problem statement, and
        Solution options.
    -   Target output file path and root tracking issue.
    -   Specific technical questions or suspected risks to inspect first.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to inspect raw sources for callers, boundary contracts,
    big-picture reuse candidates, fluent local test exemplars, and `T8` local
    invariants.
4.  Present a concise Alignment Brief in chat (saving `T1`-`T8` triage notes to
    `scratch/<slug>-triage.md`) covering 1-3 ranked options (if direction is not
    yet settled), expected depth and scope (focused feature vs. multi-milestone
    architecture), big-picture reuse candidates, and the `T1`-`T8` touchpoint
    triage; wait for Human Lead approval before running any spike or drafting.
5.  Batch-draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.org` in one pass
    following `design.org` and `writing/docs.md`, stripping `#+begin_comment`
    instruction blocks and the touchpoint checklist block, and marking
    unverified items with `[NEEDS HUMAN INPUT: ...]` or `[UNVERIFIED: ...]`. Run
    `lint_prose --profile=human-doc` on the scratch draft and fix deterministic
    findings before dispatching the critic.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) passing `scratch/<slug>-draft.org`,
    `scratch/<slug>-triage.md`, `design.org`, and `writing/docs.md` to verify
    claims against raw sources, confirm the visible scope banner is retained and
    milestone schedules or task lists stay out of the design doc, audit
    `T1`-`T8` independently for silent omissions or unverified skip adjectives,
    challenge speculative scope or overly granular helper inventories, and flag
    cross-section repetition qualitatively (output zero findings if clean).
7.  Patch real defects in the scratch draft, re-run
    `lint_prose --profile=human-doc --style-as-info` (per
    `~/.config/ai/prompts/writing/docs.md`), optionally run a single strictly
    subtractive cold pass in a fresh subagent (cut dead weight only, add zero
    claims or restructuring, default `NO_CHANGES`), and present the draft plus
    open `[NEEDS HUMAN INPUT: ...]` and deferred `[UNVERIFIED: ...]` items for
    Human Lead review.
8.  Write to the target Org file only on explicit approval.
