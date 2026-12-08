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

Draft a 1-2 page Solution Alternatives document that aligns stakeholders on a
high-level technical direction before writing a detailed Design Document.
Explore the codebase first, narrow to 1-3 candidate options in chat, batch-draft
the full document to `scratch/` in one pass, and run a clean-session source
check before human review.

## Template and guides

Read `~/.config/ai/doc-templates/alternatives.md` and
`~/.config/ai/prompts/writing/docs.md` (plus
`~/.config/ai/prompts/writing/non-technical.md` when approvers include PMs, EMs,
or TPMs) via `read_file` before asking questions or drafting.

-   Keep the metadata header (including `Project Hub: [README.md](README.md)` on
    multi-change projects) and exact section headings
    (`## 1. Context & Requirements`, `## 2. Comparison`,
    `## 3. Recommended Solution`, `## 4. Rejected Alternatives`,
    `## 5. Shared Findings & Deferred Scope`).
-   Follow the `>` blockquotes as instructions and evaluation criteria, and omit
    them from the drafted output.

## Subagent research and evidence

-   Run focused parallel `Reader` subagents (typically up to 5; stay within the
    10-process cap) using `TypeName: "self"` and `Model: "inherit"` to explore
    candidate boundaries, partner interfaces, steady-state resource footprints,
    and prototype findings.
-   Skip third-party personas (`architect`, `reviewer`, `planner`) because their
    sandboxes lack `write_file` access to `scratch/`.
-   Verify system capabilities, coupling, and limits against raw sources
    (implementation code, schemas, configs) rather than comments or docstrings
    alone.

## Collaboration and pacing

-   Stop after the Alignment Brief (Step 4) for Human Lead approval on the
    option list and differentiating criteria before drafting.
-   Draft the complete document into
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass
    once aligned:
    -   Switch to section-by-section pacing only when the Human Lead explicitly
        requests it.
-   Write to or modify the target Markdown file only after explicit Human Lead
    approval.
-   Insert `[NEEDS HUMAN INPUT: ...]` whenever research cannot verify a system
    capability or quota limit instead of guessing.

## Constraints

-   Keep the document to 1-2 pages focused on component boundaries, data flow,
    cross-team coupling, steady-state resource and quota cost, and P50-P90
    effort ranges, deferring exact schema fields and retry tuning to Section
    5.2.
-   Present the strongest version of each rejected alternative at the same level
    of detail as the recommended option (including a minimalist or
    extend-existing option and Status Quo / Do Nothing when relevant), stating
    the specific dealbreaker that ruled each out.
-   Express every effort figure in Section 2 as a P50-P90 range (for example:
    3w-5w) rather than single-point numbers.
-   Present approaches in plain prose and omit diagrams by default; ask first
    with a brief reason only when a diagram materially clarifies complex
    boundaries.
-   Remind the Human Lead to link the document from the project hub `README.md`
    (or `Overview` tab in rich-text docs) and root tracking issue.

## Execution steps

1.  Read `~/.config/ai/doc-templates/alternatives.md` and
    `~/.config/ai/prompts/writing/docs.md` (plus
    `~/.config/ai/prompts/writing/non-technical.md` for leadership approvers)
    via `read_file` without modifying target files.
2.  Ask only for missing initial context (skip items already provided inline):
    -   Paths or links to the project hub (`README.md` or `Overview` tab) and
        Problem Statement.
    -   Target output path and root tracking issue.
    -   Candidate approaches in mind and specific research questions.
3.  Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`) to inspect raw sources for each candidate direction.
4.  Present a concise Alignment Brief in chat listing 1-3 ranked options (noting
    any minimalist or Status Quo baseline), differentiating criteria, and any
    throwaway spike worth running before drafting; wait for approval.
    -   Run any approved throwaway spike in an isolated workspace, discard its
        code afterward, and carry only verified seams and measurements into the
        draft.
5.  Batch-draft the full document to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.md` in one pass,
    marking unverified facts with `[NEEDS HUMAN INPUT: ...]`.
6.  Dispatch one clean-session `Critic` subagent (`TypeName: "self"`,
    `Role: "Critic"`, `Model: "inherit"`) to verify claims against raw sources
    rather than comments or docstrings, catch strawman alternatives or missing
    P50-P90 ranges, and flag cross-section repetition qualitatively (output zero
    findings if clean).
7.  Patch real defects in the scratch draft, run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with the loaded writing
    guide(s), and present the draft plus open `[NEEDS HUMAN INPUT: ...]` items
    for Human Lead review.
8.  Write to the target Markdown file only on explicit approval.
