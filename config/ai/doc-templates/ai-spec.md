# [Project Name]: AI Working Spec

> **Audience**: Internal AI working spec for `cashpw-lead`, `cashpw-tasks`, and
> autonomous implementers. Never link this file from human design docs, CL
> descriptions, status updates, Google Chat, or Buganizer text above
> `<details>`.
>
> **How to use this template**: Follow
> `~/.config/ai/prompts/writing/for-agents.md`. Pin one-way public contracts,
> untouched boundaries, and non-obvious verification floors while leaving caller
> and target discovery (code search and bounded reverse-dependency lookup) and
> private helper factoring open at head. Keep the **Audience** banner above in
> the finished file and delete these instruction blockquotes as you write.

-   **Tracking Bug**: b/<project-bug-id>
-   **Human Design Doc**: [Design Doc Title or go/ shortlink](url) *(one-way
    link: this spec may cite human docs; human docs never link here)*
-   **Status**: `DRAFT` | `ACTIVE` | `COMPLETE`
-   **Last Verified at HEAD**: YYYY-MM-DD (against cl/<base_cl>)

## 1. End-State & 80/20 Scope Split

> State the observable end-state (caller-visible behavior, CLI or RPC semantics,
> error codes, and coupled collateral obligations such as `BUILD` visibility
> narrowing, codegen like `kindgen`, catalog updates enforced by tests, or
> `jj piper rename`). Separate P0/MVP scope from explicitly deferred follow-ups
> so autonomous waves do not gold-plate.

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

| Scope Tier | Workstream / Deliverable | Rationale or Boundary |
| :--- | :--- | :--- |
| **In Scope (MVP)** | [Core behavioral change and required collateral] | [Why required for this project] |
| **Deferred (Follow-Up)** | [Nice-to-have cleanup or future expansion] | [Track in follow-up bug b/<id> or omit from MVP] |

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

## 2. Verified Starting Target Manifest (Minimum Floor)

> **Discovery mandate**: Treat this table as a `HEAD`-verified **starting
> floor**, not a closed file list. Downstream agents must inspect current
> callers (code search) and expand affected targets via bounded
> reverse-dependency lookup before editing (narrow paths explicitly only when
> slicing small stacked PRs). Anchor pointers with symbol names or `#<heading>`
> anchors, never bare line numbers.

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

| Package or Entry Point | Role & Ownership | Untouched Boundary / Contention Note |
| :--- | :--- | :--- |
| [`SymbolName`](http://google3/path/to/file.cc?q=symbol:SymbolName) | [Component role in this change] | [Shared file contention or untouched sibling paths] |
| [`//path/to/pkg:BUILD`](http://google3/path/to/pkg/BUILD) | [Target wiring or visibility boundary] | [Packages that must stay decoupled] |

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

## 3. Public Contracts & BUILD Visibility

> Pin every one-way door so parallel waves never pick conflicting names: exact
> proto packages/messages/fields/defaults, RPC canonical status codes, CLI
> flags/subcommands, config JSON keys, backward-compatibility windows, and
> `BUILD` visibility rules. Omit private helper names, local variables, regexes,
> and step-by-step edit scripts.

-   **Public interfaces and schemas**: [Exact proto, API, CLI, or config
    contracts pinned here.]
-   **`BUILD` visibility & dependency fences**: [Target visibility rules or
    forbidden cross-package imports.]

## 4. Invariants, Trust Boundaries & Rollback

> Record non-obvious invariants in *cause → failure → rule* form: concurrency
> and lock ordering, transaction boundaries, idempotency, security/ACL trust
> boundaries, remote Capsule or sandbox isolation limits, rollback triggers, and
> untouched legacy paths.

-   **Invariant / trap**: [Cause → failure mode → mandatory rule to preserve.]
-   **Untouched boundaries & sibling coordination**: [Adjacent code, locales, or
    legacy paths that stay unchanged; require checking
    `issues readonly list-children <parent_id>` before editing.]

## 5. Non-Obvious Verification Floors & Affected-Target Discovery

> Pin checks a local editor would miss (golden rebuild commands, codegen steps,
> custom tests (`rules_hygiene_test`, `validate_skill_test`), cross-package
> difftests, live E2E or canary scripts). Phrase Blaze tests as a starting floor
> paired with mandatory affected-target discovery, never a closed target list,
> and skip routine unit-test or `jj fix` boilerplate.

-   **Non-obvious verification floor**: [Exact golden, codegen, linter, or
    E2E/canary commands.]
-   **Build floor + discovery rule**: At minimum verify the starting package
    plus affected reverse-dependency tests (bounded scope; avoid repo-wide
    wildcards) and build-file consumer lookups on shared headers or public APIs.

## 6. Observed vs. Inferred / Unknown State & Milestones

> Separate directly verified `HEAD` facts from assumptions or open questions,
> log known dead ends so workers skip wasted retries, and summarize milestone
> outcomes without hardcoding fragile task counts.

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

| Claim or Assumption | Epistemic Status (`Observed` / `Inferred` / `Unknown`) | Evidence Anchor or Resolution Gate |
| :--- | :--- | :--- |
| [Verified behavior or schema limit] | `Observed` | [File link, test run, or command output] |
| [Open compatibility or runtime question] | `Unknown` | [Check or owner needed in Phase 1 before fan-out] |

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

-   **Known dead ends**: [Approaches or commands already disproved and why.]
-   **Milestones**:
    -   **M1: [Outcome title]** (b/<id> once filed): [1-sentence outcome
        summary.]
    -   **M2: [Outcome title]** (b/<id> once filed): [1-sentence outcome
        summary.]
