# [Project name]: Design document

> Write this document for cold human engineers and partner tech leads to propose
> and defend the architecture, trade-offs, failure modes, and rollout safety.
> Match depth and length to the stakes and irreversibility of the change: keep
> focused feature designs brief and scannable in one sitting, and split
> sprawling sub-problems into linked sub-documents or tabs when one doc grows
> hard to scan. Follow `~/.config/ai/prompts/writing/docs.md`: lead with plain
> roles before code symbols, make this document self-contained with concise
> context instead of forcing readers through linked chains, and keep citations
> one-way (never link `ai-spec.md` from this document; put that pointer under a
> bottom `## For agents` heading in the project hub `README.md`).
>
> Delete all prompt blockquotes and the touchpoint checklist at the bottom
> before sharing. Leave zero `"N/A"` placeholders.

-   Author(s): @author
-   Approvers: @approver-1, @approver-2
-   Impacted partner teams: [Team names, or "None"]
-   Status: `draft` | `review` | `current` | `needs update` | `obsolete`
-   Project hub: [README.md](README.md) *(omit if standalone; link all active
    project docs from the hub)*
-   Project plan: [Project plan](link-to-project-plan) *(omit on focused
    features without a separate plan)*
-   Tracking issue: `<issue-id>`
-   Last updated: YYYY-MM-DD

## 1. Summary

> Summarize the entire document's thesis in 1-3 paragraphs. Someone who reads
> only this section should understand the core problem and the proposed solution
> without clicking links.

## 2. Context

### 2.1. Problem summary and requirements

> Explain what is broken, slow, or missing today and why it matters. State what
> qualities a solution must have, and where helpful what qualities we are not
> concerned with. Link to the Problem statement and Solution alternatives when
> written, and note any requirements added or updated since prior docs.

For prior context, see the [Problem statement](link-to-problem-statement) and
[Solution alternatives](link-to-alternatives-doc).

### 2.2. Goals

> Use a bulleted (or nested bulleted) list of qualitative outcomes free of
> solution mechanisms, stating the desired user or system outcome without naming
> files, tables, or internal implementation details.

-   [Qualitative outcome or hard constraint this design must satisfy.]

### 2.3. Non-goals

> Use a bulleted (or nested bulleted) list of only plausible adjacent items a
> reviewer might assume are in scope, with a brief reason why each is excluded.

-   [Plausible adjacent item excluded from scope, and why.]

### 2.4. Background

> Explain how the system works today prior to these changes using plain roles,
> focusing on the components and workflows relevant to this design. Define any
> ambiguous or conflicting domain terms upfront so they are used consistently
> across this doc, your schemas, and your code, and link directly to existing
> directories or docs instead of re-explaining standard infrastructure. Add
> subsections (`2.4.1`, `2.4.2`, ...) as appropriate (or link separate
> documents/tabs when background is lengthy), and delete this subsection if
> Section 2.1 already gives a cold reader enough context.

## 3. Proposal

### 3.1. Overview

> State the concrete proposed mechanism in plain roles before any code snippet,
> distilling the load-bearing tensions (such as ownership, failure boundaries,
> or rollback safety) and explaining why it wins over the rejected alternatives.
> Omit diagrams by default; ask the reader first with a single-sentence reason
> only when a diagram materially clarifies complex boundaries or state flow.

### 3.2. Details

> Order subsections (`3.2.1`, `3.2.2`, ...) so the document reads naturally from
> high-level concepts down to low-level specifics, avoiding forward references
> that force readers to jump around. Include only the topics that apply to this
> change, leaving zero `"N/A"` placeholders. Omit common scope-creep sections
> (nice-to-have wishlists, speculative runtime knobs without a rollout or
> experiment justification, newly unlocked work, and boilerplate documentation
> checklists), and move exhaustive file manifests, secondary structs, per-helper
> reuse lists, and build-target wiring to a linked appendix or a separate
> `ai-spec.md`.
>
> Include applicable core architecture subsections in natural high-to-low order:
>
> -   Data flow and mutation boundaries (runtime kinematics): end-to-end flow
>     from producer through relays to consumer, filtering and truncation points,
>     refresh cadences, online vs. offline asymmetry, error propagation and
>     deadline handling, and every state mutation or side effect (including
>     fast-path, pre-filter, or early-return skips). Omit getters, private
>     helper names, and step-by-step code recipes.
> -   Data structures and schemas (static anatomy): persisted records, wire
>     payloads, and configuration contracts with concrete before/after shapes
>     where helpful, strong types, explicit presence, key size or nesting
>     bounds, consistency or retention rules, single owner per mutable field,
>     and boundary translation so external models do not leak into core code.
> -   Big-picture reuse, consolidation, and deletion: stay at the architectural
>     level for a human audience rather than cataloging every helper or file.
>     Name a major reusable subsystem, service, schema, or key class when it
>     anchors the design; refer to collections of small helpers generally or
>     link to a directory or code search query instead of listing helpers by
>     name (put per-helper reuse manifests in `ai-spec.md`).
> -   Triggered surface-specific subsections strictly from the touchpoint
>     checklist below (placed where they read most naturally alongside the
>     architecture above, such as performance or concurrency checks before
>     rollout and partner boundaries). Tag any triggered measurement
>     intentionally deferred to a named milestone with
>     `[UNVERIFIED: measure via <command> before <milestone>]`.
> -   Test strategy and local fluency precedents: separate build-time checks,
>     control-plane validation, and runtime probes so each failure matches the
>     layer that catches it; cover flag-branch parity when gated; note which
>     changes split into verbatim refactors (no renames or API edits) vs.
>     behavior changes; and point to one or two local test files whose fixtures,
>     builders, and style new tests should match. Omit routine unit-test
>     boilerplate and closed test-target lists.
> -   Open decisions, second-order effects, and technical debt: record only
>     hard-to-reverse (one-way) open decisions awaiting approvers alongside
>     candid downsides, blunt v1 deferrals, and retired vs. incurred technical
>     debt (pairing incurred shortcuts with `<issue-id>` and paydown criteria).

## 4. Rejected alternatives

> Present only realistic alternatives a smart engineer would advocate for
> (including a minimalist or extend-existing option and status quo when
> relevant), or summarize briefly and link to `alternatives.md` when a Solution
> alternatives document already settled direction.

### 4.1. Alternative 1: [Descriptive name]

> Describe the strongest version of this option, its upsides, and the specific
> dealbreaker or trade-off that ruled it out.

### 4.2. Alternative 2: [Descriptive name]

> Describe this option, its upsides, and why we rejected it in favor of
> Section 3.

--------------------------------------------------------------------------------

## Touchpoint checklist (delete before sharing)

> Treat `T1`-`T7` as starting points and always run `T8` to catch local
> subsystem invariants outside them. During pre-draft alignment, mark each item
> `TRIGGERED`, `SKIPPED` (with a single-sentence falsifiable verified fact), or
> `SPIKE NEEDED` (run a brief throwaway spike in an isolated workspace, discard
> its code afterward, and carry only verified seams, constraints, and
> measurements into the doc). Reject unverified dismissals such as
> `"negligible"`, `"minimal"`, or `"trivial"` in both skipped justifications and
> triggered detail prose. Add subsections under Section 3.2 only for triggered
> items, then delete this checklist. Periodically prune items that never catch
> real defects so reviewers avoid over-triggering on dead checks.

-   `T1`: Hot-path serving, per-query compute, or serving optimizations
    -   Add a `Performance and resource budget` subsection under Section 3.2.
    -   Cover peak-N bounds, CPU, memory, and latency backed by a benchmark,
        replay, or throwaway spike, diff-test parity on behavior-preserving
        optimizations, and a zero-cost guard when disabled.
-   `T2`: Persisted storage, wire schema, or shared API
    -   Add `Wire and schema compatibility` and `Security and privacy`
        subsections under Section 3.2.
    -   Cover byte-size and nesting math, N-1 rollback and async push skew,
        enums with an explicit unspecified zero value and unit suffixes,
        auth/ACL checks, PII, retention, and data-deletion handling (or a
        single-sentence no-PII confirmation), and API review.
-   `T3`: Client, mobile, offline, or edge shared code
    -   Add an `Execution-environment asymmetry` subsection under Section 3.2.
    -   Cover online vs. offline differences (such as absent periodic updates),
        sampling precision vs. distance thresholds, partition-boundary
        deduplication, binary-size impact, and minimum client version.
-   `T4`: Live traffic behavior or staged rollout
    -   Add a `Rollout, gating, and kill-switches` subsection under Section 3.2.
    -   Cover default-off gating at the origin with thin pass-through relays,
        launch review tier, parallel vs. sequential arms, golden or diff-test
        gates, metric/SLO rollback triggers, instant flag flip vs. binary
        revert, and the cleanup issue.
-   `T5`: Mutable state, caches, pre-filters, async workers, or locks
    -   Add a `State, concurrency, and failure modes` subsection under Section
        3.2.
    -   Cover single state ownership, side-effect audits on fast-path or
        pre-filter skips, lock ordering and teardown, idempotency and retry
        budgets, 4xx vs. 5xx error contracts, and degraded-mode telemetry.
-   `T6`: User-facing text, UI, or external callers
    -   Add a `User surface, i18n, and abuse` subsection under Section 3.2.
    -   Cover localization, BiDi/RTL, word-order safety, accessibility, and rate
        limits or quota guards.
-   `T7`: Cross-team dependency or invalidated evergreen docs
    -   Add a `Partner boundaries and evergreen docs` subsection under Section
        3.2.
    -   Cover partner need-by dates and fallbacks aligned with the Project plan,
        plus the exact existing docs or runbooks invalidated by this change.
-   `T8`: Subsystem hazard probe (outside `T1`-`T7`)
    -   Cover inline in `Data flow and mutation boundaries` or in a custom
        Section 3.2 subsection.
    -   Inspect touched packages' agent instructions (including nested
        subdirectories), repo docs, downstream consumer-code invariants, and
        recent rollbacks for local hazards outside `T1`-`T7`.
