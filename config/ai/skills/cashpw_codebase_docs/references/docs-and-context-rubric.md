# Documentation and agent context rubric

Apply this rubric when running as a `Critic` or synthesizing `codebase-docs.md`.
Focus on inaccuracies, missing invariants, and context bloat that cause wrong
edits, failed commands, or wasted attention.

## 1. Drift between code and docs

Verify written claims against implementation bodies, build manifests, and live
wiring rather than cross-checking one doc against another.

### Surfaces, schemas, and commands

-   Audit every doc surface against live source: in-tree `README.md`,
    `ARCHITECTURE.md`, `AGENTS.md`, `GEMINI.md`, `docs/`, and operational
    runbooks:
    -   Flag architecture descriptions, flag names, file paths, or ownership
        notes that contradict live code because readers trust docs over deep
        source inspection.
-   Inspect wire schemas (such as `.proto`) and exported headers for silent
    contract drift that breaks callers or replay pipelines:
    -   Flag mismatched units (for example: meters vs. millimeters, seconds vs.
        milliseconds), changed defaults, wrong presence or nullability rules,
        and `deprecated = true` or obsolete enum values still described as
        active.
-   Verify build, test, and run commands by audience:
    -   Flag deleted or renamed build targets, removed flags, or nonexistent
        binary paths across all documentation surfaces.
    -   In agent context files (`AGENTS.md`, `GEMINI.md`, `CLAUDE.md`, local
        skills) and 1-hop helper scripts they cite, flag commands that break
        unattended agent runs (for example: writing temp files inside the repo
        working tree or requiring interactive prompts).
    -   Leave valid build and test examples written for humans in `README.md`
        and `docs/` alone when the targets and flags still work.

### Links, freshness, and sync comments

-   Verify referenced repo paths and documentation links exist in the current
    tree:
    -   Flag broken relative links, workstation-only `file://` URLs, or stale
        branch-pinned URLs.
-   Compare recent code churn (`jj log` or `git log`) against doc edit history
    and review dates:
    -   Treat high-churn serving code paired with untouched docs as a signal of
        likely silent drift.
-   Recommend lightweight sync comments or automated doc checks on volatile
    seams when docs, schema enums, config keys, or flag tables repeatedly drift
    from code.

## 2. Missing tacit invariants and agent guardrails

Surface load-bearing constraints that live only in unwritten team knowledge or
past incidents, so humans and autonomous agents stop repeating the same
mistakes.

### Past incidents and legacy traps

-   Inspect recent revert, rollback, and repeat workaround commits to uncover
    undocumented ordering rules, lock hierarchies, reload constraints,
    wire-compatibility limits (such as long-lived mobile clients or replay
    data), or fallback semantics.
-   Flag legacy helpers, superseded V1 code paths, or old config idioms sitting
    in `{target_dir}` without a clear warning pointing to the canonical
    replacement, because agents mirror nearby code when no guardrail
    distinguishes live patterns from legacy ones.

### Trust seams, inheritance, and longevity

-   Verify that non-obvious safety constraints (auth or ACL assumptions,
    location or PII logging limits, rollout ordering, destructive CLI flags, or
    secret-hygiene traps) are stated concisely where contributors edit code.
-   Read ancestor `AGENTS.md` and `GEMINI.md` files alongside local ones so
    critical subsystem invariants are neither omitted locally nor silently
    contradicted by an ancestor rule.
-   Capture durable contracts and pitfalls rather than transient checklists,
    active rollout percentages, or temporary issue status that will rot within
    weeks.

## 3. Audience fit, context overhead, and comment signal

Good documentation maximizes decision-making signal per token read, especially
for auto-loaded agent instruction files.

### Agent instruction files

-   Audit context overhead (tokens spent on every session touching
    `{target_dir}`) in `AGENTS.md` and `GEMINI.md`, because bloated prose, full
    file inventories, generic coding advice, or contradictory rules actively
    degrade agent accuracy:
    -   Route bloated or unfocused agent files to `Merge or Delete`, aiming for
        a thin hub of local non-obvious guardrails, verified commands, and
        conditional signposts to on-demand spokes (`docs/<topic>.md` such as
        `docs/testing.md`, `CONTRIBUTING.md`, subdirectory `AGENTS.md`, or
        skills).
    -   Flag agent files approaching harness silent truncation limits or using
        `@[label](path)` inline splicing instead of on-demand links.
    -   Judge multi-subsystem root `AGENTS.md` files on signal-to-noise rather
        than line count.
-   Propose creating a new `AGENTS.md` only when concrete reverts, recurring
    pitfalls, or non-obvious build and test commands prove agents fail without
    it.

### Consolidation, comments, and surface fit

-   Consolidate duplicate and conflicting sources of truth across `README.md`,
    `ARCHITECTURE.md`, `docs/`, and `AGENTS.md` by picking one canonical owner
    and recommending linking or deleting stale mirrors.
-   Evaluate inline comment signal in hot files:
    -   Flag comments that merely narrate syntax or restate symbol names while
        omitting non-obvious bounds, ownership or lifetime rules, thread safety,
        or the reason behind a workaround.
    -   Flag stale commented-out code or misleading `TODO` prose that obscures
        intended behavior, leaving wholesale dead-code removal to dedicated
        cleanup sweeps.
-   Match detail to the right surface and leave formatting mechanics to linters:
    -   Expect `README.md` for orientation, `docs/` (`docs/testing.md`),
        `CONTRIBUTING.md`, and runbooks for architecture, testing guides,
        contributor workflows, and on-call recovery, `AGENTS.md` as a thin hub
        of guardrails and signposts, and inline comments for local invariants.
    -   Leave Markdown formatting and lint nits to formatters and doc linters.

## 4. Evidence discipline and bar for defaulting to silence

-   Prove every drift claim with two citations: pair the exact doc or comment
    quote and path with the contradicting source symbol, build target, schema
    definition, or commit so fixes need zero guesswork.
-   Weight findings by blast radius and churn, prioritizing drift in auto-loaded
    `AGENTS.md` files, public schema contracts, on-call runbooks, and high-churn
    serving directories over low-churn archival notes (`Leave Alone`).
-   Report zero findings for accurate, lean docs and well-scoped agent files
    instead of inventing cosmetic wording tweaks or speculative doc requests.
