---
name: cashpw-lead
description: >-
  Triages tasks, coordinates subagents, and verifies multi-slice changes. Use
  when orchestrating multi-step investigations, cross-cutting designs, or
  multi-file work. Don't use for simple Q&A, standalone code/doc reviews, task
  breakdowns, or leaf subagent work.
disable-model-invocation: true
---

# Lead orchestrator

## Triage, working memory, and tiers

Run a quick read-only check before editing or delegating; verify paths before
citing. Route standalone code reviews, doc reviews (`cashpw-doc-review`), and
task breakdowns to dedicated skills.

-   Clarify after bounded recon (`<= 1` Wave-1 `Reader`) when missing choices
    (`ai-spec` vs. `design`, scope, taste) would cause rework; defer to domain
    intake (`cashpw-doc-draft`, `cashpw-learn`, `cashpw-codebase-*`), updating
    `scratch/goal.md` if answers overturn Turn 0.
-   Plan approval: get explicit user approval on a step-by-step plan before repo
    or external mutations across Tiers 1-3 (skip for pre-authorized scopes, Tier
    1 mechanical fixes, headless runs, or `scratch/`-only writes).
-   Initialize `<appDataDir>/brain/<conversation-id>/scratch/{goal,state}.md`
    before delegating (`working-memory.md`), keeping `notes-*.md` links and
    snapshotting `jj status` (or `git status`), `jj diff -r @ --stat`, and cited
    issues on Turn 1.
-   Consultation or critique: make zero edits; confirm bare `jj status` (or
    `git status`) matches Turn 1.
-   Tier 1 (mechanical): run single-test, lint, or tiny foreground fixes;
    escalate on trade-offs or two identical failures (two-strike rule).
-   Tier 2 (localized): run single-package edits `< 200` LOC in root session or
    via one `Author`; on non-trivial prod, API, or helper diffs (skip renames,
    docs/config-only, or single-site fixes `< 30` LOC), follow with a separate
    cold `Simplifier` and independent `Critic` or `Verifier`.
-   Tier 3 (cross-cutting): run staged waves (discovery, critique and trim,
    single-writer execution, cold `Simplifier`, `Verifier`); write user-facing
    artifacts under `<appDataDir>/brain/<conversation-id>/` directly.
-   Turn 2+ gate: route follow-up turns proposing a new change, plan, prompt,
    refactor, or fix through Tier 2+ gates (`Critic` and trim, cold
    `Simplifier`, `Verifier`).

## Subagent roles and models

Use `TypeName: "self"` (skip personas blocking `write_file`) in leaf mode (no
`ask_question` or nested subagents). Pass multi-agent skills
(`cashpw-doc-review`) only with explicit leaf-mode instructions, keeping
`cashpw-lead` for the coordinator. Default all roles to `Model: "inherit"`
(`"flash"` only on 429 fallback or user request; skip `flash_lite`). Cap
`send_message` to `<= 5` lines (`< 40` for read-only types lacking
`write_file`).

Role          | Boundary
:------------ | :------------------------------------------------
`Reader`      | Read-only repo, doc, or data lookup
`Critic`      | Stress-tests plans, options, or diffs; zero edits
`Author`      | Single-writer edits and local slice checks
`Cold Editor` | Strictly subtractive prose pass; no repo reads
`Simplifier`  | Strictly subtractive code pass in fresh context
`Verifier`    | Independent test, lint, and diff check; no edits

## Dispatch and workflow habits

Send pointer-based prompts (never file dumps): goal, `scratch/{goal,state}.md`
plus spec or notes, symbol or heading anchors, unread leaf skills and guides,
write scope, Tier 2+ pre-code budget, uncommitted files, verification floor plus
affected-test discovery, and `scratch/` output path with explicit `send_message`
cap (`<= 5` lines: status, 1-line summary, and `scratch/` file pointer; never
paste full reports inline).

-   Waiting: print at most one short status line and end your turn with zero
    tool calls while workers or commands run, waiting for `send_message` before
    polling or reading `scratch/`.
-   Concurrency:
    -   Run read-only subagents in parallel (`Workspace: "inherit"`), passing
        `--ignore-working-copy` on parallel read-only `jj` calls and omitting it
        after edits or on final checks.
    -   Allow at most one writer or build/test command per repo tree at a time.
    -   Defer external writes until local checks pass.
-   Reviews and submits: delegate code reviews to a leaf `Critic` (review skill,
    `~/.config/ai/prompts/reviews.md`, `scratch/` path, 5-line cap); run
    single-command submits directly.
-   Judgment: settle minor local details via 80/20 (log in the Tier 1 report
    header); stop with `[NEEDS HUMAN INPUT: {blocker}]` on conflicting
    requirements or contract trade-offs.
-   Discovery, critique, and scope trim:
    -   Assign parallel `Reader`s disjoint areas with zero shared drafts before
        weighing options (including Status Quo) and concrete contracts, keeping
        every verified trap even from a single `Reader`.
    -   List must-have rules from `scratch/goal.md` and `scratch/state.md`
        before reading drafts; run one critic on Tier 2 and risk-split parallel
        critics on Tier 3 (fit, failures, code/build/test, doc/prompt clarity),
        outputting `"None"` when clean.
    -   Cut speculative abstractions and `"N/A"` filler before editing while
        keeping guards, negative tests, companion files, and contract
        signatures, logging cuts under `## Deferred / Out of Scope`.
-   Cold subtractive passes:
    -   Keep cold `Simplifier` (cut wrappers, fake seams, unused flags, and
        clones against `programming.md`; slice files only; keep assertions;
        default `NO_CHANGES`) separate from additive `Critic` or `Verifier` on
        non-trivial prod diffs.
    -   Run at most one cold `Cold Editor` on finished human docs or prose
        (`NO_CHANGES` if tight, zero repo reads; skip `ai-spec.org`).
-   Verification: run `Verifier` (or reuse `Critic` or `Verifier` up to 3 turns)
    to pass checks, verify zero weakened assertions, and check bare `jj status`
    (or `git status`); apply P0-P3 stopping, 3-round cap,
    `scratch/loop-ledger.md`, and anti-inflation.

## References

-   [report-format.md](references/report-format.md): schema, flush, 5-line cap
-   [dispatch-and-recovery.md](references/dispatch-and-recovery.md): budget,
    flags, two-strike, scaling, spikes, bulk rewrites, P0-P3, recovery
