# [Project Name]: AI Working Spec

> **Audience**: Internal AI working spec for `cashpw-lead`, task breakdown, and
> autonomous implementers. Never link this file from human design docs, change
> descriptions, status updates, team chat, or issue-tracker text above
> `<details>` (the sole allowed inbound reference is a bottom `## For agents`
> link in the project hub `README.md`).
>
> **How to use this template**: Follow
> `~/.config/ai/prompts/writing/for-agents.md`. Pin settled design decisions,
> reuse targets, one-way public contracts, untouched boundaries, fluent test
> exemplars, and non-obvious verification floors while leaving caller and target
> discovery (code search and bounded reverse dependencies) and private helper
> factoring open at head. Keep the **Audience** banner above in the finished
> file and delete these instruction blockquotes as you write.

-   **Project Hub**: [README.md](README.md) *(omit if standalone)*
-   **Tracking Issue**: `<issue-id>`
-   **Human Design Doc**: [Design Doc Title](url) *(one-way link: this spec may
    cite human docs; human docs never link here)*
-   **Status**: `DRAFT` | `ACTIVE` | `COMPLETE`
-   **Last Verified at HEAD**: YYYY-MM-DD (`<base-revision>`)

## 1. End-State & 80/20 Scope Split

> State the observable end-state (caller-visible behavior, CLI or RPC semantics,
> error codes, and coupled collateral obligations such as build-target
> visibility narrowing, code generators, catalog updates enforced by tests, or
> VCS file renames). Separate P0/MVP scope from explicitly deferred follow-ups
> so autonomous waves do not gold-plate.

<!-- mdformat off(reason: standard GFM table rendering) -->

| Scope Tier | Workstream / Deliverable | Rationale or Boundary |
| :--- | :--- | :--- |
| **In Scope (MVP)** | [Core behavioral change and required collateral] | [Why required for this project] |
| **Deferred (Follow-Up)** | [Follow-up cleanup or future expansion] | [Track in follow-up issue `<issue-id>` or omit from MVP] |

<!-- mdformat on -->

### 1.1 Settled Decisions & Rejected Alternatives

> Lock upstream architectural choices inherited from the Design Document or
> Solution Alternatives so downstream task runners do not reopen settled
> questions or re-introduce rejected approaches.

-   **Locked decision**: [Choice adopted and 1-line rationale.]
-   **Rejected alternative**: [Approach ruled out and why not to revisit it.]

## 2. Verified Starting Target Manifest & Reuse Targets

> **Discovery mandate**: Treat the starting manifest as a **minimum floor**
> verified at head, not a closed file list. Downstream agents must inspect
> current callers (code search) and expand affected targets via bounded reverse
> dependencies before editing (narrow paths explicitly only when slicing small
> stacked changes). Anchor pointers with symbol names or `#<heading>` anchors,
> never bare line numbers.

<!-- mdformat off(reason: standard GFM table rendering) -->

| Package or Entry Point | Role & Ownership | Untouched Boundary / Contention Note |
| :--- | :--- | :--- |
| [`SymbolName`](path/to/file.cc#SymbolName) | [Component role in this change] | [Shared file contention or untouched sibling paths] |
| [`path/to/pkg/`](path/to/pkg/) | [Build wiring or visibility boundary] | [Packages that must stay decoupled] |

<!-- mdformat on -->

### 2.1 Reuse & Consolidation Manifest

> Name existing helpers, types, or modules downstream tasks must reuse,
> consolidate, or delete instead of writing parallel copies.

-   [`ExistingHelper`](path/to/helper.cc): `Reuse` | `Consolidate` | `Delete`
    ([boundary or callsite note]).

## 3. Public Contracts, Ownership Seams & Build Visibility

> Pin every one-way door so parallel waves never pick conflicting names: exact
> schema packages/messages/fields/defaults, RPC canonical status codes, CLI
> flags/subcommands, config JSON keys, backward-compatibility windows, and
> build-target visibility rules. Include compact per-milestone internal data
> shapes and ownership seams (single owner per mutable field, stage types). Omit
> private helper names, local variables, regexes, and step-by-step edit scripts.

-   **Public interfaces and schemas**: [Exact API, schema, CLI, or config
    contracts pinned here.]
-   **Internal data shapes & ownership seams**: [Compact per-milestone state
    shapes and which component owns mutation.]
-   **Build visibility & dependency fences**: [Target visibility rules or
    forbidden cross-package imports.]

## 4. Invariants, Trust Boundaries & Rollout Rules

> Record non-obvious invariants in *cause -> failure -> rule* form: concurrency
> and lock ordering, transaction boundaries, idempotency, fast-path side
> effects, security/ACL trust boundaries, remote-worker or sandbox isolation
> limits, and untouched legacy paths. Pin feature-flag gating, diff-test or
> replay gates, rollback triggers, and cleanup rules when live traffic is
> touched.

-   **Invariant / trap**: [Cause -> failure mode -> mandatory rule to preserve.]
-   **Rollout & gating rules**: [Default-off flag at origin, flag-branch parity,
    diff-test or replay gate, rollback switch, and cleanup issue `<issue-id>`.]
-   **Untouched boundaries & sibling coordination**: [Adjacent code, locales, or
    legacy paths that stay unchanged; require inspecting the parent issue's
    child tasks before editing.]

## 5. Non-Obvious Verification Floors & Local Test Exemplars

> Pin checks a local editor would miss (golden rebuild commands, codegen steps,
> custom hygiene or schema validation tests, cross-package diff tests, live E2E
> or canary scripts). Phrase test commands as a starting floor paired with
> mandatory affected-target discovery, never a closed target list, and skip
> routine unit-test or auto-formatting boilerplate. Link 1-2 local fluent test
> files showing preferred builders, fixtures, and matchers.

-   **Non-obvious verification floor**: [Exact golden, codegen, linter, or
    E2E/canary commands.]
-   **Build floor + discovery rule**: At minimum verify the starting package
    plus tests that depend on it (bounded to a subtree; avoid repo-wide
    wildcards) and build-file consumer lookups on shared headers or public APIs.
-   **Local fluent test exemplars**: [1-2 repo test file paths to match for
    fluency and helpers.]

## 6. Observed vs. Inferred / Unknown State & Milestones

> Separate directly verified head facts from assumptions or open questions, log
> known dead ends so workers skip wasted retries, and summarize milestone
> outcomes without hardcoding fragile task counts.

<!-- mdformat off(reason: standard GFM table rendering) -->

| Claim or Assumption | Epistemic Status (`Observed` / `Inferred` / `Unknown`) | Evidence Anchor or Resolution Gate |
| :--- | :--- | :--- |
| [Verified behavior or schema limit] | `Observed` | [File link, test run, or command output] |
| [Open compatibility or runtime question] | `Unknown` | [Check or owner needed in Phase 1 before fan-out] |

<!-- mdformat on -->

-   **Known dead ends**: [Approaches or commands already disproved and why.]
-   **Milestones**:
    -   **M1: [Outcome title]** (`<issue-id>` once filed): [1-sentence outcome
        summary.]
    -   **M2: [Outcome title]** (`<issue-id>` once filed): [1-sentence outcome
        summary.]
