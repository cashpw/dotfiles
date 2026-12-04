# Documentation and Agent Context Rubric

Apply this rubric when running as a `Critic` or synthesizing `codebase-docs.md`.
Focus on inaccuracies, missing invariants, and context bloat that cause wrong
edits, failed commands, or wasted attention.

## 1. Code-vs-Doc Truth Drift

Verify written claims against implementation bodies, `BUILD` rules, and live
wiring rather than cross-checking one doc against another.

-   **Check every doc surface against source**: Audit in-tree `README.md`,
    `ARCHITECTURE.md`, `AGENTS.md`, `GEMINI.md`, `g3doc/`, operational playbooks
    under `googledata/production/playbooks/`, and external team or agent docs
    under `//depot/configs/` and `//depot/company/`.
    -   Flag architecture descriptions, flag names, file paths, or ownership
        notes that contradict live code because readers trust docs over deep
        source inspection.
-   **Audit `.proto` and public API docstrings**: Inspect wire schemas and
    exported headers for silent contract drift that breaks callers or replay
    pipelines.
    -   Flag mismatched units (e.g., meters vs. millimeters, seconds vs.
        milliseconds), changed defaults, wrong presence or nullability rules,
        and `deprecated = true` or obsolete enum values still described as
        active.
-   **Verify build, test, and run commands by audience**:
    -   Flag deleted or renamed Blaze targets, removed flags, or nonexistent
        binary paths across all documentation surfaces.
    -   In agent context files (`AGENTS.md`, `GEMINI.md`, `CLAUDE.md`, local
        skills) and 1-hop helper scripts they cite, flag bare `blaze` or `bazel`
        commands where agents require `blaze-for-agents`, and flag workflows
        that write temp files inside CitC.
    -   Leave standard `blaze test` or `blaze run` examples in human-targeted
        `README.md` and `g3doc/` pages alone when the targets and flags are
        still valid.
-   **Catch dead links and non-portable targets**:
    -   Verify referenced `http://google3/...` paths exist at `HEAD` (or in the
        active workspace for local edits) and resolve critical `go/` shortlinks
        before trusting them.
    -   Flag broken relative links, workstation-only `file://` URLs, or
        `?cl=head` links that break branch or CitC previews.
-   **Spot churn divergence and stale review dates**: Compare recent code churn
    against doc edit history and g3doc `freshness:` review dates; high-churn
    serving code paired with untouched docs signals likely silent drift.
-   **Recommend `IfThisThenThat` anchors on volatile seams**: When docs,
    `.proto` enums, config keys, or flag tables repeatedly drift out of sync
    with code, recommend pairing `IfChange` and `ThenChange` sync comments so
    Piper presubmits catch future drift automatically.

## 2. Missing Tacit Invariants and Agent Guardrails

Surface load-bearing constraints that live only in unwritten team knowledge or
past incidents, so humans and autonomous agents stop repeating the same
mistakes.

-   **Mine reverts, rollbacks, and repeat fix CLs**: Inspect recent revert and
    workaround CLs to uncover undocumented ordering rules, lock hierarchies,
    reload constraints, wire-compatibility limits (such as long-lived mobile
    clients or replay data), or fallback semantics.
-   **Flag deprecated patterns that agents keep copying**: Look for legacy
    helpers, superseded V1 code paths, or old config idioms still sitting in
    `{target_dir}` without a clear warning pointing to the canonical
    replacement, because agents mirror nearby code when no guardrail
    distinguishes live patterns from legacy ones.
-   **Check trust, privacy, and operational seams**: Verify that non-obvious
    safety constraints (RPC ACL or End User Credentials assumptions, location or
    PII logging limits, rollout ordering, destructive CLI flags, or CitC
    world-readability traps) are stated concisely where contributors edit code.
-   **Verify ancestor-to-local agent inheritance**: Read parent directory
    `AGENTS.md` and `GEMINI.md` files alongside local ones so critical subsystem
    invariants are neither omitted locally nor silently contradicted by an
    ancestor rule.
-   **Keep invariants evergreen**: Ask docs to capture durable contracts and
    pitfalls rather than transient checklists, active rollout percentages, or
    temporary bug status that will rot within weeks.

## 3. Audience Fit, Context Tax, and Comment Signal

Good documentation maximizes decision-making signal per token read, especially
for auto-loaded agent instruction files.

-   **Audit agent context tax in `AGENTS.md` and `GEMINI.md`**: Auto-loaded
    agent files consume context budget in every session touching `{target_dir}`,
    so bloated prose, full file inventories, generic coding advice, or
    contradictory rules actively degrade agent accuracy.
    -   Route bloated or unfocused agent files to `Merge or Delete`, aiming for
        a thin hub of local non-obvious guardrails, verified commands, and
        conditional signposts to on-demand spokes (`g3doc/<topic>.md` such as
        `g3doc/testing.md`, `CONTRIBUTING.md`, subdirectory `AGENTS.md`, or
        skills); flag agent files approaching Jetski's `24,000`-byte silent
        truncation limit or using `@[label](path)` inline splicing instead of
        on-demand links, and judge multi-subsystem root `AGENTS.md` files on
        signal-to-noise rather than line count.
    -   Do not propose creating a new `AGENTS.md` unless concrete reverts,
        footguns, or non-obvious build and test commands prove agents fail
        without it.
-   **Consolidate duplicate and conflicting sources of truth**: When
    `README.md`, `ARCHITECTURE.md`, `g3doc/`, `AGENTS.md`, or `//depot/company/`
    copies describe the same flow or table differently, pick one canonical owner
    and recommend linking or deleting the stale mirror so updates stop
    diverging.
-   **Evaluate inline comment signal in hot files**:
    -   Flag comments that merely narrate syntax or restate symbol names while
        omitting non-obvious bounds, ownership or lifetime rules, thread safety,
        or the "why" behind a workaround.
    -   Flag stale commented-out code or misleading `TODO` prose that obscures
        intended behavior, leaving wholesale dead-code removal to dedicated
        cleanup sweeps.
-   **Match detail to the right surface**: Expect `README.md` to cover entry
    points and orientation, `g3doc/` (such as `g3doc/testing.md`),
    `CONTRIBUTING.md`, and playbooks to cover architecture, testing guides,
    contributor workflows, and on-call recovery, `AGENTS.md` to act as a thin
    hub of non-obvious guardrails, verification commands, and conditional
    signposts, and inline comments to cover local invariants.
-   **Leave formatting mechanics to linters**: Keep findings focused on
    accuracy, missing invariants, and context tax rather than Markdown
    formatting or g3doc lint nits (handled by `md-lint` and
    `g3doc-documentation`).

## 4. Evidence Discipline and Silence-First Bar

-   **Prove every drift claim with two citations**: Pair the exact doc or
    comment quote and path with the contradicting source symbol, `BUILD` target,
    proto definition, or Piper CL so fixes need zero guesswork.
-   **Weight by blast radius and churn**: Prioritize drift in auto-loaded
    `AGENTS.md` files, public `.proto` contracts, on-call playbooks, and
    high-churn serving directories over low-churn archival notes
    (`Leave Alone`).
-   **Stay silent when clean**: Report zero findings for accurate, lean docs and
    well-scoped agent files instead of inventing cosmetic wording tweaks or
    speculative doc requests.
