---
name: cashpw-doc-review
description: >-
  Reviews formal project documents (Overview, Background, Problem Statement,
  Solution Options, Design Document, Project Plan, Retrospective, or AI Working
  Spec) against templates in ~/.config/ai/doc-templates/ and working engineering
  or leadership docs (iterative drafts and comment triage), checking raw
  sources, proportionality, and design touchpoints. Use when critiquing a
  project doc, working doc draft, review comment thread, or AI working spec for
  clarity, soundness, or stage readiness. Don't use for code reviews or drafting
  docs from scratch (cashpw-doc-draft).
---

# Project document review

Run a cold-context source and clarity review against the matched template (when
applicable) and audience guide. Output zero findings on clean checks.

## Workflow

1.  Ask for the document path or content if not provided inline.
2.  Match formal project docs to their template under
    `~/.config/ai/doc-templates/` (`overview.org`, `background.org`,
    `problem-statement.org`, `solution-options.org`, `design.org`,
    `project-plan.org`, `retrospective.org`, or `ai-spec.org`), skipping
    template checks for working drafts or comment triage. Read the matched
    audience guide under `~/.config/ai/prompts/writing/` (`writing-style.md` is
    already `always_on`) and run `lint_prose` upfront:

    Document type                     | Guide              | Profile
    :-------------------------------- | :----------------- | :--------------
    Engineering doc or comment review | `docs.md`          | `human-doc`
    Plan, retro, or leadership doc    | `non-technical.md` | `non-technical`
    `ai-spec.org`                     | `for-agents.md`    | `agent-spec`

    ```bash
    lint_prose --profile=human-doc --style-as-info path/to/design.org
    # Stdin fallback: --syntax=org or --stdin-filename=<name>.org
    # If not on PATH: python3 -S -B ~/.config/ai/lint_prose/lint_prose.py
    ```

3.  Run a cold `Critic` (`TypeName: "self"`, `Role: "Critic"`,
    `Model: "inherit"`; skip `architect`, `reviewer`, `planner`, which lack
    `write_file` access to `scratch/`):

    -   Run inline when in leaf mode (`<subagent_reminder>` present).
    -   Use 1 cold `Critic` for 1-2 pagers or focused docs; split into up to 3
        parallel `Critic`s only on large multi-section design docs or specs.
    -   Pass document, matched template (when applicable), and guide paths;
        verify claims against live raw sources (code, schemas, configs, tests),
        write findings to `<appDataDir>/brain/<conversation-id>/scratch/`, and
        write `None` when clean.

4.  Consolidate findings (severity, section, issue, concrete fix) plus
    high-impact open questions, omitting clean checks.

5.  Present the review. Run (or recommend when read-only) one strictly
    subtractive cold pass with the Step 2 guide after content gaps close on
    sustained human docs or working drafts (`NO_CHANGES` when tight; skip
    `ai-spec.org` and short edits passing `lint_prose`).

## Review criteria

### Raw-source accuracy, clarity, and fences

-   Verify call paths, defaults, schema bounds, helpers, flags, and metrics
    against live implementation code; flag stale links, renamed symbols, or
    missing `[UNVERIFIED: ...]` / `[NEEDS HUMAN INPUT: ...]`.
-   Skim only the opening paragraphs, headings, and tables cold (without inline
    code names) to verify a busy reader gets the main point, ask, audience, and
    plain causal chain without link-chasing.
-   Flag anything that hurts skimmability, buries core claims, or argues from
    earlier drafts or one reviewer's comment instead of present truth (for
    example: paragraph walls, table numbers repeated in prose, or load-bearing
    footnotes).
-   Flag cross-section repetition, walls of bold bullets, and `ai-spec.org`
    leaks into human docs (belongs only under `* For agents` in `overview.org`).

### Proportionality, soundness, and reuse

-   Check soundness for the doc's stage: verified baseline evidence for the
    problem, hard constraints (SLOs, QPS, quotas, privacy), comparison against
    alternatives including status quo / do nothing, accepted steady-state costs,
    and second-order operational effects or schedule risks.
-   Size scrutiny to callers, scale, irreversibility, and recovery cost; sketch
    a brief greenfield baseline and challenge excess glue, indirection,
    speculative features, unrequested knobs, or strawman alternatives.
-   Check failure modes, rollback hazards, production verification, missing or
    superficial reuse (and overly granular helper lists in human design docs
    that belong in `ai-spec.org`), and premature (flag-fork) or overdue
    unification.

### Template alignment and stage readiness

-   When reviewing a formal template doc, verify `#+begin_quote` sits below
    `#+begin_docmeta` (`Audience:` on `ai-spec.org`), `#+begin_comment` blocks
    are stripped, `overview.org` owns shared metadata while sibling docs keep
    `Author`, `Status`, `Last updated` (reviewers in rich-text review table),
    multi-change docs link from `overview.org` (sibling tabs; `ai-spec.org`
    separate), and content respects stage boundaries (no solutions in Problem,
    wire schemas in Options, schedules in Design, per-change tasks in Plan).
-   `design.org`: verify high-to-low flow under `Details` and audit `T1`-`T8`
    independently against `design.org`'s checklist: raise a `P0`/`P1` blocker
    for any silently omitted triggered touchpoint (including `T8` invariants/
    rollbacks) or unverified skip adjective (`"negligible"`, `"minimal"`,
    `"trivial"`), confirm
    `[UNVERIFIED: measure via <command> before <milestone>]`, zero `"N/A"`, and
    stripped checklist.
-   `ai-spec.org`: verify public contracts, ownership seams, and verification
    floors with open discovery per `writing/for-agents.md`, without private
    helper recipes or closed target lists.
