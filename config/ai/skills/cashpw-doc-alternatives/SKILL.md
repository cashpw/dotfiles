---
name: cashpw-doc-alternatives
description: >-
  Aligns on 1-3 ranked candidate options upfront, then batch-drafts a Solution
  Alternatives document following ~/.config/ai/doc-templates/alternatives.md
  with a fresh critic pass against raw sources. Use when comparing candidate
  technical directions before a detailed design. Don't use for detailed design
  docs (cashpw-doc-design), doc reviews (cashpw-doc-review), or prose editing
  (cashpw-edit).
---

# Solution alternatives drafting

Draft a concise Solution alternatives document that aligns stakeholders on a
high-level technical direction before writing a detailed Design document.
Explore the codebase first, narrow to 1-3 candidate options in chat, batch-draft
the full document to `scratch/` in one pass, and run a clean-session source
check before human review.

## Template and guides

Read `~/.config/ai/doc-templates/alternatives.md` and
`~/.config/ai/prompts/writing/docs.md` (plus
`~/.config/ai/prompts/writing/non-technical.md` when approvers include PMs, EMs,
or TPMs) via `read_file` before asking questions or drafting.

-   Treat the template as the canonical source for metadata, section structure,
    comparison criteria, effort-range rules, and deferred-scope boundaries.
-   Follow the `>` blockquotes as instructions and omit them from the drafted
    output.

## Research, spikes, and collaboration

-   Run focused parallel `Reader` subagents (staying within the 10-process cap)
    using `TypeName: "self"` and `Model: "inherit"` to verify candidate
    boundaries, partner interfaces, resource footprints, and prototype findings
    against raw sources (implementation code, schemas, configs) rather than
    comments or docstrings alone.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Stop after the Alignment Brief (Step 4) for Human Lead approval on the
    option list, differentiating criteria, and any throwaway spike before
    drafting:
    -   Run any approved throwaway spike in an isolated workspace, discard its
        code afterward, and carry only verified seams and measurements into the
        draft.
-   Batch-draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    once aligned (switch to section-by-section pacing only when the Human Lead
    explicitly requests it).
-   Insert `[NEEDS HUMAN INPUT: ...]` whenever research cannot verify a system
    capability or quota limit instead of guessing.
-   Write to or modify the target Markdown file only after explicit Human Lead
    approval, and remind the Human Lead to link the document from the project
    hub (`README.md` or rich-text `Overview` tab) and root tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/alternatives.md` and
    `~/.config/ai/prompts/writing/docs.md` (plus
    `~/.config/ai/prompts/writing/non-technical.md` for leadership approvers)
    via `read_file` without modifying target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   Paths or links to the project hub (`README.md` or `Overview` tab) and
        Problem statement.
    -   Target output path and root tracking issue.
    -   Candidate approaches in mind and specific research questions.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to inspect raw sources for each candidate direction.
4.  Present a concise Alignment Brief in chat listing 1-3 ranked options (noting
    any minimalist or status quo baseline), differentiating criteria, and any
    throwaway spike worth running before drafting; wait for approval.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    following the template and writing guide(s), marking unverified facts with
    `[NEEDS HUMAN INPUT: ...]`. Run `lint_prose --profile=human-doc` on the
    scratch draft and fix deterministic findings before dispatching the critic.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) passing the draft, template, and
    writing guide(s) to verify claims against raw sources, enforce template
    rules (including full-strength rejected alternatives and P50-P90 ranges),
    and flag cross-section repetition qualitatively (output zero findings if
    clean).
7.  Patch real defects in the scratch draft, run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with the loaded writing
    guide(s), and present the draft plus open `[NEEDS HUMAN INPUT: ...]` items
    for Human Lead review.
8.  Write to the target Markdown file only on explicit approval.
