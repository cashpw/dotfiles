---
name: cashpw-doc-problem
description: >-
  Aligns on verified problem scope and baseline evidence upfront, then
  batch-drafts a concise Problem Statement following
  ~/.config/ai/doc-templates/problem-statement.org with a clean-session source
  check. Use when framing a problem and measurable success criteria before
  proposing solutions. Don't use for architectural options
  (cashpw-doc-options) or doc reviews (cashpw-doc-review).
---

# Problem statement drafting

Draft a concise Problem statement that aligns stakeholders on what is broken,
why it matters now, and what measurable outcome defines success. Gather
raw-source evidence and align on scope upfront, batch-draft the full doc to
`scratch/` in one pass, and run a clean-session critic pass before human review.

## Template and guides

Read `~/.config/ai/doc-templates/problem-statement.org` and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting.

-   Treat the template as the canonical source for metadata, Org-mode syntax,
    section structure, and content rules (including baseline measurement checks
    and keeping technical solutions out).
-   Keep and tailor the template's `#+begin_quote` scope banner below the
    `#+begin_docmeta` block in the drafted output, follow the `#+begin_comment`
    ... `#+end_comment` blocks as starting prompts, and omit all comment blocks.

## Research and collaboration

-   Run focused parallel `Reader` subagents (staying within the 10-process cap)
    using `TypeName: "self"` and `Model: "inherit"` to inspect raw sources (live
    code, issue trackers, postmortems, and baseline dashboards or queries)
    rather than trusting secondhand summaries alone.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Stop after the Alignment Brief (Step 4) for Human Lead approval before
    drafting, then batch-draft the full document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.org` in one pass
    (switch to section-by-section pacing only when the Human Lead explicitly
    requests it).
-   Insert `[NEEDS HUMAN INPUT: ...]` whenever research cannot locate a metric,
    quota, or SLO target instead of guessing.
-   Write to or modify the target Org file only after explicit Human Lead
    approval, and remind the Human Lead to link the document from the project
    hub (`overview.org` or rich-text `Overview` tab) and root tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/problem-statement.org` and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without modifying
    target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   The problem area.
    -   Project hub path (`overview.org` or rich-text `Overview` tab), sibling
        `background.org` if present, target output path, and root tracking
        issue.
    -   Specific questions to guide research.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to gather raw-source evidence across the codebase, issue
    tracker, postmortems, and baseline metrics.
4.  Present a concise Alignment Brief in chat (problem boundary, non-scope,
    verified baseline evidence or missing baseline instrumentation, and open
    questions) and wait for approval before drafting.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.org` in one pass
    following the template and writing guide, marking missing facts with
    `[NEEDS HUMAN INPUT: ...]`. Run `lint_prose --profile=human-doc` on the
    scratch draft and fix deterministic findings before dispatching the critic.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) passing the draft, template, and
    writing guide to verify claims against raw sources, enforce template rules
    (including retaining the visible scope banner and keeping technical
    solutions out), and flag cross-section repetition qualitatively (output zero
    findings if clean).
7.  Patch real defects in the scratch draft, re-run
    `lint_prose --profile=human-doc --style-as-info` (per
    `~/.config/ai/prompts/writing/docs.md`), optionally run a single strictly
    subtractive cold pass in a fresh subagent (cut dead weight only, add zero
    claims or restructuring, default `NO_CHANGES`), and present the draft plus
    open `[NEEDS HUMAN INPUT: ...]` items for Human Lead review.
8.  Write to the target Org file only on explicit approval.
