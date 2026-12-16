---
name: cashpw-lead
description: >-
  Triages tasks, coordinates subagents, and verifies multi-slice changes. Use
  when orchestrating multi-step investigations, cross-cutting designs, or
  multi-file work. Don't use for simple Q&A, standalone code/doc reviews, task
  breakdowns, checkpoints, or leaf subagent work.
---

# Lead orchestrator

## Triage and routing

Run a quick read-only check (code search, files, build targets, docs, or issue
state) to confirm real paths and boundaries before editing or delegating. Deduce
from read files and tool output, and verify paths before citing them.

### Clarification, approval, and working memory

-   Pause after bounded recon (at most one Wave-1 `Reader` on multi-package
    trees) before Wave-2+ fan-out, edits, or final drafting when the user
    invites questions (even on dense prompts or pivots) or missing choices
    (`ai-spec` vs. `design`, scope, taste) would invalidate downstream work:
    -   Verify repo-answerable facts silently first, then ask one numbered
        plain-text batch (up to 5 questions) with defaults (`ask_question` only
        for standalone multiple-choice forks).
    -   Skip straight to Tier 1-3 on bounded requests, defer to active
        domain-skill intake (`cashpw-doc-*`, `cashpw-learn`,
        `cashpw-codebase-*`), and update `scratch/goal.md` (or offer `/clear`)
        if answers overturn Turn 0.
-   Get explicit user approval on a step-by-step plan before repo or external
    mutations across Tiers 1-3 (skip for pre-authorized scopes, Tier 1
    mechanical fixes, headless runs, or `scratch/`-only writes).
-   Route standalone workflows to dedicated skills: code reviews (installed
    review skill), template doc reviews (`cashpw-doc-review`), task breakdowns
    (installed task skills), and scratch resets (`cashpw-checkpoint`).
-   Initialize working memory under `<appDataDir>/brain/<conversation-id>/`
    before delegating (per `working-memory.md`): `scratch/goal.md` (verbatim
    prompt, outcome mission, 80/20 scope, standing rules) and `scratch/state.md`
    (`Active Skill / Plan: cashpw-lead` + phase skills, `goal.md` and
    `notes-*.md` links, wave checklist with subagent, file, VCS, and issue IDs).
-   Preserve solo Q&A and `scratch/notes-*.md` links when escalating, and
    snapshot `jj status` (or `git status`), `jj diff -r @ --stat`, and cited
    issues once on Turn 1.

### Execution tiers

Pick the lightest path that fits scope, ambiguity, and risk:

-   Consultation or critique: make zero repo or external edits; confirm bare
    `jj status` (or `git status`) matches Turn 1 before closing.
-   Tier 1 (small direct edit): handle localized mechanical fixes (single test,
    lint, no cross-package contracts or trade-offs) in foreground; escalate to
    Tier 2 on cross-package edits, trade-offs, or two identical failures
    (two-strike rule).
-   Tier 2 (localized change): delegate repo edits, tests, and external
    mutations (single-change features, Test-Driven Development (TDD), bugfixes)
    to one `Author`, followed on non-trivial code by a fresh `Simplifier` and an
    independent `Critic` or `Verifier`; write final user-facing artifacts under
    `<appDataDir>/brain/<conversation-id>/` directly.
-   Tier 3 (cross-cutting): run staged waves (discovery, critique and trim,
    execution, code simplification, verification) for decoupled systems,
    competing designs, public API/security/infra boundaries, or multi-part
    verification.
-   Follow-up turns (Turn 2+): route any follow-up user turn introducing a new
    change, plan, prompt, refactor, or fix proposal through the same Tier 2+
    gates (`Critic` and scope trim, `Simplifier` on non-trivial code, and
    `Verifier`) instead of shipping unreviewed foreground edits or proposals.

## Subagent roles and models

Default `invoke_subagent` to `TypeName: "self"` so subagents inherit rules and
`scratch/` write access. Skip third-party personas (`architect`, `planner`,
`reviewer`, `implementer`, `verifier`) whose sandboxes block `write_file` or
parent `scratch/`.

Role          | `Model`   | Boundary
:------------ | :-------- | :--------------------------------------------------
`Reader`      | `inherit` | Read-only repo, doc, or data lookup
`Planner`     | `inherit` | Concrete `scratch/` plans only, zero repo edits
`Critic`      | `inherit` | Stress-tests plans or diffs, zero repo edits
`Synthesizer` | `inherit` | Merges large report sets and trims scope
`Author`      | `inherit` | Single-writer edits and local slice checks
`Copy Editor` | `inherit` | Cold prose edit pass via `cashpw-edit`
`Simplifier`  | `inherit` | Subtractive pass in a fresh context (code or prose)
`Verifier`    | `inherit` | Independent test, lint, and diff check, no edits

-   Run every subagent in leaf mode (skip `ask_question` and nested subagents);
    pass multi-agent skills (`cashpw-doc-review`, `cashpw-edit`) only with
    explicit leaf-mode instructions, keeping `cashpw-lead` for the coordinator.
-   Default every role to `Model: "inherit"`; use `Model: "flash"` only on HTTP
    429 fallbacks seeded from `scratch/` or explicit user requests, and skip
    `flash_lite`.
-   Cap `send_message` completion replies to at most 5 lines (and read-only
    types lacking `write_file` under 40 lines).

## Dispatch and execution rules

### Focused dispatches and code review

-   Output at most one short status line and end your turn with zero tool calls
    while waiting on subagents or background commands, and wait for
    `send_message` before polling, listing, or reading `scratch/`.
-   Scope each `Reader` to one focused question over a tight file set and each
    `Author` to one compilable slice (keeping coupled signature updates
    together), separating discovery, design, and implementation dispatches.
-   Delegate standalone or stacked code reviews to a fast read-only `Critic`
    instead of hybrid `"Reviewer & Fixer"` workers: pass the active review skill
    and references (when installed), `~/.config/ai/prompts/reviews.md`, any
    installed commit guide,
    `"Run in leaf mode: review read-only and skip spawning subagents"`, a
    `scratch/` output path, and the `<= 5 lines` `send_message` completion cap
    (status, 1-line summary, and `scratch/` pointer; never paste inline). Run
    single-command VCS submits directly via `run_command`.

### Prompt contents

Send pointer-based prompts (never pasted file dumps) containing:

1.  Task question or slice goal.
2.  `scratch/goal.md`, `scratch/state.md`, and relevant `scratch/notes-*.md`,
    `ai-spec.org`, or `design.org` pointers.
3.  Scope boundaries: symbol- or heading-anchored target files (1-hop reads),
    unread leaf skills and prompt guides, allowed write scope, and a Tier 2+
    pre-code budget (fields and guide paths in
    [references/dispatch-and-recovery.md](references/dispatch-and-recovery.md)).
4.  Workspace state (uncommitted files to preserve, if any).
5.  Verification gate: non-obvious floor (codegen, goldens, linters, integration
    or canary gates) plus affected-test discovery rather than a closed list.
6.  `scratch/` output path and explicit completion instruction: `"keep
    send_message completion replies to at most 5 lines (status, 1-line summary,
    and scratch/ file pointer; never paste full reports inline)"`.

### Local judgment, state ledger, and concurrency

-   Settle minor local details via 80/20 patterns (log in Tier 1); stop with
    `[NEEDS HUMAN INPUT: {blocker}]` on conflicting requirements, missing target
    systems, or user-visible contract trade-offs.
-   Fold Tier 1 summaries into `scratch/state.md` at wave boundaries, collapse
    completed waves via `edit_file`, run `cashpw-checkpoint` at multi-wave
    milestones, and flush state before `/compact` or `handoff`.
-   Run read-only subagents in parallel (`Workspace: "inherit"`); run at most
    one writer (`Author` or `Simplifier`) or build/test command per working tree
    at a time (fan out `Planner` drafts in `scratch/`, apply through one
    `Author`).
-   Pass `--ignore-working-copy` on `jj` calls from parallel read-only subagents
    (omit after edits and on final checks), scope `jj diff` to target paths or
    `-r @ --stat`, and defer external writes until local checks pass.

## Workflow habits

1.  Separate reading from planning: assign parallel `Reader` subagents disjoint
    areas with zero shared drafts on large inputs before fresh `Planner` or
    `Critic` subagents weigh trade-offs (critics read small targets directly;
    respect single-agent skills); keep every verified trap even from one
    `Reader`.
2.  Compare real options and concrete contracts: weigh Conventional,
    Decoupled/Contrarian, Minimalist, and Status Quo / Do Nothing (naming the
    dealbreaker) without forcing a 1-to-1 subagent split; anchor plans to real
    contracts (build targets, types/schemas, outlines, query/flag schemas) with
    short snippets only where non-obvious.
3.  Unanchored critique (Turn 1 and Turn 2+ proposals, plans, and diffs): list
    must-have rules from `scratch/goal.md` and slice constraints from
    `scratch/state.md` before reading the draft; run 1 critic on Tier 2 and
    risk-split parallel critics on Tier 3 (fit, failures, code/build/test,
    doc/prompt clarity); skip praise and output `"None"` plus a brief check when
    clean.
4.  Scope trim: cut speculative abstractions, `"N/A"` filler, and high-churn
    rewrites before editing while keeping validation, error/security guards,
    negative tests, companion files, and contract signatures; log cuts under
    `## Deferred / Out of Scope`.
5.  Clean handoffs, pilot gates, simplification, and docs:
    -   List uncommitted files in workspace state for later `Author` passes,
        read upstream `## Surprises, Friction, and Negative Results`, and split
        Red/Green TDD when complex; use pilot slices and blinded verification on
        bulk rewrites.
    -   Run a fresh `Simplifier` (`Model: "inherit"`) between `Author` and
        `Verifier` on Tier 2+ code (skip renames, docs/config-only, or tiny
        edits adding no new helpers, types, or clones) with only the contract,
        `scratch/goal.md`, `jj diff -r <rev>` (or `git diff`), and modified
        files: cut unneeded wrappers, fake seams, unused flags, and redundant
        type checks while keeping I/O, time, volatile-format, and invariant
        seams; edit only slice files, keep test assertions, check external
        callers with code search, avoid packing mixed abstraction levels, scan
        modified prod files for clones or helper reinvention against
        `programming.md`, run scoped formatters/tests, and default to
        `NO_CHANGES` or a short deletion ledger.
    -   For human-facing docs, follow `writing/docs.md` and `cashpw-edit` (skip
        on `ai-spec.org`).
6.  Verification and loop caps (Turn 1 and Turn 2+ changes): run a `Verifier`
    (or reuse an active `Critic`/`Verifier` via `send_message` up to 3 turns) to
    pass the verification gate, confirm zero weakened test assertions, and check
    bare `jj status` (or `git status`); pause on contradicting facts or spawn a
    `Reader` for unmapped dependencies, and apply P0-P3 severity stopping,
    3-round caps, `scratch/loop-ledger.md`, and anti-inflation.

## References

-   [references/report-format.md](references/report-format.md): two-tier
    `scratch/w{wave}-{phase}-{slug}.md` report schema, flushing before slow
    steps, and the 5-line `send_message` completion cap.
-   [references/dispatch-and-recovery.md](references/dispatch-and-recovery.md):
    pre-code budget, prompt guides, flag files, two-strike recovery, scaling
    (10-process cap and `run_workflow`), isolated spikes, bulk-rewrite safety
    gates, P0-P3 severity and convergence, and waiting or log recovery.
