---
name: cashpw-doc-retrospective
description: >-
  Mines the issue tree and prior docs for evidence-backed findings, aligns on
  key outcomes upfront, then batch-drafts a Retrospective following
  ~/.config/ai/doc-templates/retrospective.org with a clean-session source check.
  Use when closing out a project and comparing outcomes against plan. Don't use
  for doc reviews (cashpw-doc-review).
---

# Project retrospective drafting

Draft a concise Retrospective comparing shipped outcomes and actual timelines
against the original plan. Mine the root project issue tree and prior documents
first, align on headline findings and missing metrics in chat, batch-draft the
full document to `scratch/` in one pass, and run a clean-session source check
before human review.

## Template and guides

Read `~/.config/ai/doc-templates/retrospective.org`,
`~/.config/ai/prompts/writing/docs.md`, and
`~/.config/ai/prompts/writing/non-technical.md` via `read_file` before asking
questions or drafting.

-   Treat the template as the canonical source for metadata, Org-mode syntax,
    section structure, issue-mining guardrails (including milestone window
    reconstruction and actual-effort accounting), and open-issue cleanup rules.
-   Keep and tailor the template's `#+begin_quote` scope banner below the
    `#+begin_docmeta` block in the drafted output, and omit all
    `#+begin_comment` ... `#+end_comment` instruction blocks.

## Research and collaboration

-   Run focused parallel `Reader` subagents (staying within the 10-process cap)
    using `TypeName: "self"` and `Model: "inherit"` to mine primary records (the
    root project issue, child milestone and task issues, any linked tracking
    list, key submitted changes, live code and docs, and prior project docs)
    rather than trusting earlier plans or status summaries alone.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Stop after the Alignment Brief (Step 4) for Human Lead confirmation of
    reconstructed windows, headline outcomes, design divergences, open child
    issues, and missing actuals before drafting, then batch-draft the complete
    document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.org` in one pass
    (switch to section-by-section pacing only when the Human Lead explicitly
    requests it).
-   Mark missing production metrics, actual SWE-week effort, or reasons for
    scope cuts with `[NEEDS HUMAN INPUT: ...]` instead of guessing.
-   Write to the target Org file or update tracker issues only after explicit
    Human Lead approval, and remind the Human Lead to link the Retrospective
    from the project hub (`overview.org` or rich-text `Overview` tab) and root
    tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/retrospective.org`,
    `~/.config/ai/prompts/writing/docs.md`, and
    `~/.config/ai/prompts/writing/non-technical.md` via `read_file` without
    modifying target files.
2.  Ask only for missing initial inputs (skip items already provided inline):
    -   Root project issue and any optional tracking list.
    -   Paths or links to the project hub (`overview.org` or rich-text
        `Overview` tab) and prior project documents.
    -   Target output file path and headline production outcomes or lessons to
        highlight.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to mine primary records following the template's
    issue-mining guardrails.
4.  Present a concise Alignment Brief in chat summarizing reconstructed windows,
    key divergences, still-open child issues, and missing metric or effort
    questions; wait for approval before drafting.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.org` in one pass
    following the template and writing guides, marking missing actuals with
    `[NEEDS HUMAN INPUT: ...]`. Run `lint_prose --profile=non-technical` on the
    scratch draft and fix deterministic findings before dispatching the critic.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) passing the draft, template, and
    writing guides to verify the visible scope banner is retained alongside
    dates, divergences, permanent doc updates, and open issue states against
    primary records and flag cross-section repetition qualitatively (output zero
    findings if clean).
7.  Patch real defects in the scratch draft, re-run
    `lint_prose --profile=non-technical --style-as-info` (per
    `~/.config/ai/prompts/writing/docs.md`), optionally run a single strictly
    subtractive cold pass in a fresh subagent with
    `~/.config/ai/prompts/writing/docs.md` and
    `~/.config/ai/prompts/writing/non-technical.md` (cut dead weight only, add
    zero claims or restructuring, default `NO_CHANGES`), and present the draft
    plus open `[NEEDS HUMAN INPUT: ...]` items for Human Lead review.
8.  Write to the target Org file or update tracker issues only on explicit
    approval.
