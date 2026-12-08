# [Project Name]: Design Document

> Write this document for cold human engineers and partner tech leads to propose
> and defend the architecture, trade-offs, failure modes, and rollout safety.
> Target 0.5-2 pages for focused features (1-5 changes) and 2-4 pages for
> multi-milestone or cross-team designs. Follow
> `~/.config/ai/prompts/writing/docs.md`: lead with plain roles before code
> symbols, make this document self-contained with concise context instead of
> forcing readers through linked chains, and keep citations one-way (never link
> `ai-spec.md` from this document; put that pointer under a bottom
> `## For agents` heading in the project hub `README.md`).
>
> Delete all prompt blockquotes and the Touchpoint Trigger Matrix at the bottom
> before sharing. Leave zero `"N/A"` placeholders.

-   **Author(s)**: @author
-   **Approvers**: @approver-1, @approver-2
-   **Impacted Partner Teams**: [Team names, or "None"]
-   **Status**: `DRAFT` | `IN_REVIEW` | `APPROVED` | `SUPERSEDED`
-   **Project Hub**: [README.md](README.md) *(omit if standalone; link all
    active project docs from the hub)*
-   **Project Plan**: [Project Plan](link-to-project-plan) *(omit on focused
    features without a separate plan)*
-   **Tracking Issue**: `<issue-id>`
-   **Last Updated**: YYYY-MM-DD

## 1. Proposal & Decision

> Keep Section 1 on Page 1. Open with 3-5 sentences of essential background (and
> link to the Problem Statement and Solution Alternatives when written), then
> use plain unbolded anchor labels (`Objective:`, `Decision:`, `Non-goals:`) so
> skimming readers can jump straight to a point. Keep `Objective:` qualitative
> and free of solution mechanisms. State the concrete mechanism in `Decision:`
> using plain roles before any code snippet (distilling the 2-3 load-bearing
> tensions). Compare 2-3 realistic options below (including a minimalist or
> extend-existing option and Status Quo when relevant), or replace the table
> with a 1-paragraph summary and link when a Solution Alternatives doc already
> settled direction. List only plausible non-goals with a 1-sentence reason
> each. Omit diagrams by default; ask the reader first with a 1-sentence reason
> only when a diagram materially clarifies complex boundaries or state flow.

For prior context, see the [Problem Statement](link-to-problem-statement) and
[Solution Alternatives](link-to-alternatives-doc).

Objective: [Desired user or system outcome and hard constraints, without naming
the chosen mechanism.]

Decision: [Concrete proposed mechanism in plain roles and boundaries, explaining
why it wins over the alternatives below.]

<!-- mdformat off(reason: standard GFM table rendering) -->

| Option | Approach | Key Upside | Dealbreaker or Accepted Cost |
| :--- | :--- | :--- | :--- |
| (Recommended) [Option A] | [1-line mechanism] | [Main strength] | [Accepted downside] |
| [Minimalist / Extend Existing] | [1-line mechanism] | [Smallest blast radius] | [Why insufficient] |
| [Status Quo / Do Nothing] | [Keep current flow] | [Zero build cost] | [Ongoing cost of inaction] |

<!-- mdformat on -->

Non-goals:

-   [Plausible adjacent item excluded from scope, and why.]

## 2. Architecture

> Separate static anatomy (2.1) from runtime flow and side effects (2.2), and
> record reused, consolidated, or deleted code explicitly (2.3). Keep prose in
> plain roles; show only the 1-2 primary public boundary contracts that prove a
> seam, moving exhaustive file manifests, secondary structs, and build-target
> wiring to a linked appendix or a separate `ai-spec.md`.

### 2.1 Data Structures & Schemas

> Describe persisted records, wire payloads, and configuration contracts with
> concrete before/after shapes where helpful: strong types, explicit presence,
> key size or nesting bounds, read/write consistency or retention rules, single
> owner per mutable field, and boundary translation so external models do not
> leak into core code. Note any requirements added or updated since prior docs
> and define ambiguous domain terms once so names match code and schemas.

### 2.2 Data Flow & Mutation Boundaries

> Trace runtime execution end to end (producer -> relays -> consumer): filtering
> and truncation points, refresh cadences, online vs. offline asymmetry, error
> propagation and deadline handling, and every state mutation or side effect
> (including fast-path, pre-filter, or early-return skips). Omit getters,
> private helper names, and step-by-step code recipes.

### 2.3 Existing Code Reused, Consolidated, or Deleted

> List existing helpers, services, or schemas this design reuses, consolidates,
> or retires before introducing anything new. Also record retired vs. incurred
> technical debt (pair incurred shortcuts with `<issue-id>` and paydown
> criteria).

<!-- mdformat off(reason: standard GFM table rendering) -->

| Component or Helper | Action | Rationale or Boundary |
| :--- | :--- | :--- |
| [Existing component/path] | Reuse / Consolidate / Delete | [Why; note any shortcut `<issue-id>`] |

<!-- mdformat on -->

## 3. Open Decisions & Accepted Trade-Offs

> Record only hard-to-reverse (one-way) open decisions awaiting approvers (2-3
> options, recommendation, and candid downsides) alongside accepted trade-offs
> and blunt v1 deferrals (intentional edge cases or scale limits left out and
> why). Delete the open-decisions prompt once resolved.

-   [Open decision or accepted trade-off, recommendation, and downside.]

## 4. Test Strategy & Local Fluency Precedents

> Always keep this section brief and specific. Separate static build-time
> checks, control-plane validation, and runtime probes so each failure matches
> the layer that catches it. Include flag-branch parity when gated, note which
> changes split into verbatim refactors (no renames or API edits) vs. behavior
> changes, and point to 1-2 concrete local test files whose helpers and style
> new tests should mirror. Omit routine unit-test boilerplate and closed
> test-target lists.

-   Verification floors: [Non-obvious build-time, control-plane, runtime, or
    diff-test checks.]
-   Flag-branch parity: [Both flag-off and flag-on behavior verified; omit if
    ungated.]
-   Refactor vs. behavior split: [Pure move/extraction commits separated from
    behavior edits; omit if single change.]
-   Local fluent test exemplars: [1-2 repo paths showing preferred fixtures,
    builders, and assertions.]

## 5. Surface-Specific Design Checks

> Populate this section strictly with the `###` subsections triggered by the
> Touchpoint Trigger Matrix below during alignment triage. Tag any triggered
> measurement deferred to a named milestone with
> `[UNVERIFIED: measure via <command> before <milestone>]`. Delete this entire
> `## 5` heading when no `###` subsections populate it.

--------------------------------------------------------------------------------

## Touchpoint Trigger Matrix (delete before sharing)

> Treat T1-T7 as starting points and use T8 to catch subsystem-local invariants
> outside them. During pre-draft alignment, mark each row `TRIGGERED`, `SKIPPED`
> (with a 1-line falsifiable verified fact; avoid unverified labels like
> "negligible", "minimal", or "trivial"), or `SPIKE NEEDED`. Include only
> triggered `###` subsections in Section 5 above, then delete this matrix.
> Revisit this matrix after roughly 10 design docs and remove rows that never
> catch real defects so reviewers avoid over-triggering on dead checks.

<!-- mdformat off(reason: standard GFM table rendering) -->

| ID | Trigger surface | Section 5 `###` heading and required specifics |
| :--- | :--- | :--- |
| T1 | Hot-path serving or per-query compute | `### Performance & Resource Budget`: peak-N bound; CPU, memory, and latency backed by a benchmark, replay, or throwaway spike; zero-cost guard when disabled. |
| T2 | Persisted storage, wire schema, or shared API | `### Wire & Schema Compatibility` and `### Security & Privacy`: byte-size and nesting math, N-1 rollback and async push skew, enums with an explicit unspecified zero value and unit suffixes, auth/ACL checks, PII, retention, and data-deletion handling (or a 1-line no-PII confirmation), and API review. |
| T3 | Client, mobile, offline, or edge shared code | `### Execution-Environment Asymmetry`: online vs. offline differences (such as absent periodic updates), sampling precision vs. distance thresholds, partition-boundary deduplication, binary-size impact, and minimum client version. |
| T4 | Live traffic behavior or staged rollout | `### Rollout, Gating & Kill-Switches`: default-off flag at the origin with thin pass-through relays, launch review tier, parallel vs. sequential arms, golden or diff-test gate, metric/SLO rollback triggers, instant flag flip vs. binary revert, and cleanup issue. |
| T5 | Mutable state, caches, async workers, or locks | `### State, Concurrency & Failure Modes`: single state owner, side-effect audit on fast-path or pre-filter skips, lock ordering and teardown, idempotency and retry budgets, 4xx vs. 5xx error contract, and degraded-mode telemetry. |
| T6 | User-facing text, UI, or external callers | `### User Surface, i18n & Abuse`: localization, BiDi/RTL, word-order safety, accessibility, and rate limits or quota guards. |
| T7 | Cross-team dependency or invalidated evergreen docs | `### Partner Boundaries & Evergreen Docs`: partner need-by dates and fallbacks aligned with the Project Plan, plus the exact 1-3 existing docs or runbooks invalidated by this change. |
| T8 | Subsystem hazard probe (outside T1-T7) | Inline in Section 2.2 or a custom `###` subsection: check touched packages' agent instructions, repo docs, and recent rollbacks for local invariants outside T1-T7. |

<!-- mdformat on -->
