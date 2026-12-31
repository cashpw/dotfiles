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

## Triage and execution tiers

Run a quick read-only lookup on the immediate target files in the foreground
before editing or delegating, offloading broader scans to a `Reader` and
verifying paths before citing. Route standalone code reviews, doc reviews
(`cashpw-doc-review`), and task breakdowns to dedicated skills.

-   Consultation or critique: make zero edits; confirm bare `jj status` (or
    `git status`) matches Turn 1.
-   Shared boundaries (always route to an independent `Critic` or `Verifier`,
    regardless of line count): wire or schema contracts, public APIs or headers,
    storage or permission/ownership configs, rollout flags or configs, edits or
    deletions of test assertions, broad reverse-dependency impact, or 2+
    matching failures.
-   Tier 1 (mechanical): run single-test, lint, or tiny foreground fixes
    touching no shared boundaries; escalate on trade-offs, shared boundaries, or
    a two-strike stop.
-   Tier 2 (localized):
    -   Offload broader lookups to a `Reader` before editing in the main
        session, and keep localized single-package edits in the main session
        (for small contained changes) or delegate to one `Author` when edits or
        verification output would crowd coordinator context.
    -   Run a cold `Simplifier` on larger prod, API, or helper diffs (skipping
        renames, docs/config-only diffs, or tiny single-site fixes that add no
        helpers, types, wrappers, or clones applies only to `Simplifier`, never
        to `Critic` or `Verifier` on shared boundaries), followed by an
        independent `Critic` or `Verifier`.
-   Tier 3 (cross-cutting): run staged waves (discovery, critique and trim,
    single-writer execution, cold `Simplifier`, `Verifier`):
    -   Write user-facing artifacts under
        `<appDataDir>/brain/<conversation-id>/` directly, running sustained
        prose through `Cold Reader` then `Cold Editor` (skip `ai-spec.org`).
-   Turn 2+ gate: route follow-up turns proposing a new change, plan, prompt,
    refactor, or fix through Tier 2+ gates (`Critic` and trim, cold
    `Simplifier`, `Verifier`).
-   Clarification and approval: follow `GEMINI.md` before multi-`Reader`
    fan-out, Tier 2/3 plans, or shared-boundary edits (defer to
    `cashpw-doc-draft`, `cashpw-learn`, or `cashpw-codebase-*`, and update
    `scratch/goal.md` if answers overturn Turn 0).

## Working memory

-   Initialize `<appDataDir>/brain/<conversation-id>/scratch/{goal,state}.md`
    before delegating (`working-memory.md`), pinning
    `## Settled decisions and waivers` in `scratch/goal.md` and keeping
    `notes-*.md` links.
-   Snapshot `jj status` (or `git status`), `jj diff -r @ --stat`, and cited
    issues on Turn 1.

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

## Dispatch and concurrency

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
-   Judgment: settle minor local details via 80/20 (log in the report header);
    stop with `[NEEDS HUMAN INPUT: {blocker}]` on conflicting requirements or
    contract trade-offs.

## Discovery and scope trim

-   Assign parallel `Reader`s disjoint areas with zero shared drafts before
    weighing options (including Status Quo) and concrete contracts, keeping
    every verified trap even from a single `Reader`.
-   List must-have rules from `scratch/goal.md` and `scratch/state.md` before
    reading drafts; run one critic on Tier 2 and risk-split parallel critics on
    Tier 3 (fit, failures, code/build/test, doc/prompt clarity), outputting
    `"None"` when clean.
-   Cut speculative abstractions and `"N/A"` filler before editing while keeping
    guards, negative tests, companion files, and contract signatures, logging
    cuts under `## Deferred / Out of Scope`.

## Review passes and verification

-   Clean review inputs: pass `Critic`, `Simplifier`, and `Verifier` only the
    canonical spec or contract, diff, verification outputs, and
    `## Settled decisions and waivers` from `scratch/goal.md`, omitting the
    author's scratch notes.
-   Cold subtractive passes:
    -   Keep cold `Simplifier` (cut wrappers, fake seams, unused flags, and
        clones against `programming.md`; preserve
        `## Settled decisions and waivers`; slice files only; keep assertions;
        default `NO_CHANGES`) separate from additive `Critic` or `Verifier` on
        larger prod diffs.
    -   Run at most one cold `Cold Editor` (`NO_CHANGES` when already tight,
        zero repo reads) after factual `Critic` gaps close on sustained human
        prose, including direct user-facing artifacts (skip `ai-spec.org`).
-   Cold structure check: run [Cold Reader](references/cold-reader-critic.md) on
    human docs, evaluation summaries, and multi-section drafts or artifacts
    before subtractive `Cold Editor` (skip `ai-spec.org`).
-   Verification: run `Verifier` (or reuse a live `Critic` or `Verifier` while
    its context stays focused on the same slice; spawn fresh once context
    crowds) to pass checks, verify zero weakened assertions, and check bare
    `jj status` (or `git status`); apply P0-P3 stopping, 3-round cap,
    `scratch/loop-ledger.md`, and anti-inflation.

## References

-   [report-format.md](references/report-format.md): schema, flush, 5-line cap
-   [dispatch-and-recovery.md](references/dispatch-and-recovery.md): budget,
    flags, two-strike stop, clean review inputs, scaling, spikes, bulk rewrites,
    P0-P3, recovery
-   [cold-reader-critic.md](references/cold-reader-critic.md): cold structure
    and skim critique (pre-polish)
