# [Project name]: AI working spec

> Audience: internal AI working spec for `cashpw-lead`, task breakdown, and
> autonomous implementers. Never link this file from human design docs, change
> descriptions, status updates, team chat, or issue-tracker text above
> `<details>` (the sole allowed inbound reference is a bottom `## For agents`
> link in the project hub `README.md`).
>
> How to use this template: follow `~/.config/ai/prompts/writing/for-agents.md`.
> Pin settled design decisions, reuse targets, one-way public contracts,
> untouched boundaries, fluent test exemplars, and non-obvious verification
> floors while leaving caller and target discovery (code search and bounded
> reverse dependencies) and private helper factoring open at head. Keep the
> Audience banner above in the finished file and delete these instruction
> blockquotes as you write.

-   Project hub: [README.md](README.md) *(omit if standalone)*
-   Tracking issue: `<issue-id>`
-   Human design doc: [Design doc title](url) *(one-way link: this spec may cite
    human docs; human docs never link here)*
-   Status: `draft` | `review` | `current` | `needs update` | `obsolete`
-   Last verified at HEAD: YYYY-MM-DD (`<base-revision>`)

## 1. End-state and 80/20 scope split

> State the observable end-state (caller-visible behavior, CLI or RPC semantics,
> error codes, and coupled collateral obligations such as build-target
> visibility narrowing, code generators, catalog updates enforced by tests, or
> VCS file renames). Separate P0/MVP scope from explicitly deferred follow-ups
> so autonomous waves do not gold-plate.

<!-- mdformat off(reason: standard GFM table rendering) -->

| Scope tier | Workstream / deliverable | Rationale or boundary |
| :--- | :--- | :--- |
| In scope (MVP) | [Core behavioral change and required collateral] | [Why required for this project] |
| Deferred (follow-up) | [Follow-up cleanup or future expansion] | [Track in follow-up issue `<issue-id>` or omit from MVP] |

<!-- mdformat on -->

### 1.1. Settled decisions and rejected alternatives

> Lock upstream architectural choices inherited from the Design document or
> Solution alternatives so downstream task runners do not reopen settled
> questions or re-introduce rejected approaches.

-   Locked decision: [Choice adopted and a single-sentence rationale.]
-   Rejected alternative: [Approach ruled out and why not to revisit it.]

## 2. Verified starting target manifest and reuse targets

> Discovery mandate: treat the starting manifest as a minimum floor verified at
> head, not a closed file list. Downstream agents must inspect current callers
> (code search) and expand affected targets via bounded reverse dependencies
> before editing (narrow paths explicitly only when slicing small stacked
> changes). Anchor pointers with symbol names or `#<heading>` anchors, never
> bare line numbers.

<!-- mdformat off(reason: standard GFM table rendering) -->

| Package or entry point | Role and ownership | Untouched boundary / contention note |
| :--- | :--- | :--- |
| [`SymbolName`](path/to/file.cc#SymbolName) | [Component role in this change] | [Shared file contention or untouched sibling paths] |
| [`path/to/pkg/`](path/to/pkg/) | [Build wiring or visibility boundary] | [Packages that must stay decoupled] |

<!-- mdformat on -->

### 2.1. Reuse and consolidation manifest

> Name existing helpers, types, or modules downstream tasks must reuse,
> consolidate, or delete instead of writing parallel copies.

-   [`ExistingHelper`](path/to/helper.cc): `Reuse` | `Consolidate` | `Delete`
    ([boundary or callsite note]).

## 3. Public contracts, ownership seams, and build visibility

> Pin every one-way door so parallel waves never pick conflicting names: exact
> schema packages/messages/fields/defaults, RPC canonical status codes, CLI
> flags/subcommands, config JSON keys, backward-compatibility windows, and
> build-target visibility rules. Include compact per-milestone internal data
> shapes and ownership seams (single owner per mutable field, stage types). Omit
> private helper names, local variables, regexes, and step-by-step edit scripts.

-   Public interfaces and schemas: [Exact API, schema, CLI, or config contracts
    pinned here.]
-   Internal data shapes and ownership seams: [Compact per-milestone state
    shapes and which component owns mutation.]
-   Build visibility and dependency fences: [Target visibility rules or
    forbidden cross-package imports.]

## 4. Invariants, trust boundaries, and rollout rules

> Record non-obvious invariants in *cause -> failure -> rule* form: concurrency
> and lock ordering, transaction boundaries, idempotency, fast-path side
> effects, security/ACL trust boundaries, remote-worker or sandbox isolation
> limits, and untouched legacy paths. Pin feature-flag gating, diff-test or
> replay gates, rollback triggers, and cleanup rules when live traffic is
> touched.

-   Invariant or trap: [Cause -> failure mode -> mandatory rule to preserve.]
-   Rollout and gating rules: [Default-off flag at origin, flag-branch parity,
    diff-test or replay gate, rollback switch, and cleanup issue `<issue-id>`.]
-   Untouched boundaries and sibling coordination: [Adjacent code, locales, or
    legacy paths that stay unchanged; require inspecting the parent issue's
    child tasks before editing.]

## 5. Non-obvious verification floors and local test exemplars

> Pin checks a local editor would miss (golden rebuild commands, codegen steps,
> custom hygiene or schema validation tests, cross-package diff tests, live E2E
> or canary scripts). Phrase test commands as a starting floor paired with
> mandatory affected-target discovery, never a closed target list, and skip
> routine unit-test or auto-formatting boilerplate. Link one or two local fluent
> test files showing preferred builders, fixtures, and matchers.

-   Non-obvious verification floor: [Exact golden, codegen, linter, or
    E2E/canary commands.]
-   Build floor and discovery rule: At minimum verify the starting package plus
    tests that depend on it (bounded to a subtree; avoid repo-wide wildcards)
    and build-file consumer lookups on shared headers or public APIs.
-   Local fluent test exemplars: [One or two repo test file paths to match for
    fluency and helpers.]

## 6. Observed vs. inferred or unknown state and milestones

> Separate directly verified head facts from assumptions or open questions, log
> known dead ends so workers skip wasted retries, and summarize milestone
> outcomes without hardcoding fragile task counts.

<!-- mdformat off(reason: standard GFM table rendering) -->

| Claim or assumption | Epistemic status (`Observed` / `Inferred` / `Unknown`) | Evidence anchor or resolution gate |
| :--- | :--- | :--- |
| [Verified behavior or schema limit] | `Observed` | [File link, test run, or command output] |
| [Open compatibility or runtime question] | `Unknown` | [Check or owner needed in Phase 1 before fan-out] |

<!-- mdformat on -->

-   Known dead ends: [Approaches or commands already disproved and why.]
-   Milestones:
    -   M1 (`<issue-id>` once filed): [Outcome title] - [Single-sentence outcome
        summary.]
    -   M2 (`<issue-id>` once filed): [Outcome title] - [Single-sentence outcome
        summary.]
