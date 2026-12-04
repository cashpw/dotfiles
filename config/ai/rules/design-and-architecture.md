---
trigger: model_decision
description: >-
  Use when designing systems, drafting design or alternatives docs, refactoring
  module boundaries, evolving shared APIs or schemas, or shaping error
  contracts. Hand off storage, distributed state, concurrency, overload, and
  telemetry to data-and-concurrency.md; load api-and-data-exemplars.md for
  concrete API/data prototypes. Skip for localized edits or when
  cashpw-codebase-critique lenses are loaded.
---

<design_and_architecture>

## Reframing, Tradeoffs, and Depth

-   **Reframe & tradeoffs**: Before adding a cache, flag, or layer, ask what
    disappears by shifting ownership, narrowing contracts, or dropping variants;
    state priority (`A > B > C`), check the Pareto frontier, and log
    downsides/revisit triggers.
-   **Pre-impl litmus**:
    -   Before locking a schema, API, or module, draft 2 1-page interfaces with
        2-3 callsites around 2-3 core concepts.
    -   If a naive in-memory impl takes > 1-2 days, simplify; audit
        `.proto`/headers cold before server code.
-   **Stability carving & orchestration**:
    -   Split stable, specifiable sub-problems from volatile policy; keep stable
        solvers out of framework callbacks.
    -   Layer orchestration and one-way views above stable primitives ("Build
        Above, Not Between") over central bidirectional solvers.
-   **Collaborators, nouns & axes**:
    -   Inject lifetime collaborators and read runtime flags once at
        construction (no mid-lifetime tearing); pass per-call work to methods;
        model slow-moving core nouns over narrow methods or catch-all bags.
    -   Untangle braided policy, time, and order only when today's interface
        shrinks; skip speculative hooks.
-   **Config-punt & codecs**:
    -   Pull complexity down with self-tuning defaults; expose knobs only for
        caller policy or single-site kill-switches with retirement rules.
    -   Keep parsers strict (no dialect knobs or silent coercions); allow
        serializer knobs only for forms every conformant parser accepts.

## Boundaries, Contracts, and Evolution

-   **Seams, call tracing & delegation**:
    -   Merge inseparable helpers; pull single-caller branches from shared code
        (uniform dispatchers ok); parameterize seams by capability
        (`enable_mtu_check`), not caller identity (`is_product_x`); inject fakes
        via ctors/package seams over test hooks.
    -   Preserve static backwards call tracing: prefer direct calls, typed
        dispatch tables, and one composition root over stringly-typed event
        buses, reflection dispatch, or import-time self-registration.
    -   Chained calls (`a.getB().doThing(...)`) → Remove Middleman (`A` holds
        data) or Hide Delegate (`A` coordinates).
-   **Wire hygiene & extensions**:
    -   Split wire/storage types day 1; keep DB row IDs and refactorable
        source/package names off wires; isolate V2 cutovers behind one seam.
    -   Extend high-fan-in types via separate targets (no internal splicing);
        refuse untyped string-bag escape hatches.
-   **Semantics, bounds & handle split**:
    -   Keep semantics strong for clients yet loose for future impls; hide
        layout, map order, and raw errors behind opaque interfaces with explicit
        non-API bounds.
    -   Split entity identity (ID/handle) from mutable capability in stateful
        graphs so concurrent/read-only views skip honor-system `const`.
-   **Resources, events & updates**:
    -   One owner per mutable field (`OUTPUT_ONLY effective_*` for dynamic
        defaults), async convergence via `reconciling`, `OUTPUT_ONLY` lifecycle
        `state` via transition verbs (`FAILED_PRECONDITION`),
        `*_UNSPECIFIED = 0` enums over `bool`, split multi-axis enums.
    -   Put zero-drift retries/tokens in ephemeral transport events, not
        canonical state; ship finite day-1 pagination with opaque tokens; use
        `FieldMask`, delta ops, and repeated messages over wholesale replace.
-   **Accretion, naming & comments**:
    -   Change amplification, hidden load, > 1-2 sentence contracts, or clean
        `<100`-line CLs accreting around one mechanism signal misplaced
        boundaries; step back and reshape the shared seam.
    -   One precise name per concept; comment only non-obvious contracts, units,
        bounds, invariants, and why. Use a 3-move refutation
        (`naive shortcut -> physical cliff -> invariant`) on hot-path
        tricks/workarounds so maintainers keep load-bearing guards.

## State Space, Errors, and Performance

-   **State space & restraint**: Shrink legal states over growing test matrices;
    avoid zero/empty as absent/unknown (sentinels only if un-suppliable and
    un-producible); skip hyper-typing or checks costing more complexity than
    bugs prevented.
-   **Errors & shape-over-branches**:
    -   Make benign edge calls total/idempotent; mask bounded recoverable
        transients in one boundary; keep permanent faults loud.
    -   Replace `if (empty)`/`first`/`last` guards or flag matrices with
        half-open ranges, identity values, or closed variants.
-   **Paired boundary invariants**: Check invariants at write/encode and
    read/decode boundaries; return contextual errors plus bounded anomaly
    counters on serving paths; reserve fail-fast exits for startup/offline jobs
    and crash assertions for tests (per language crash-safety rules).
-   **Fast internals & property checks**:
    -   Keep public APIs clean (peak-`N` sketch, bulk APIs for N+1 cliffs, flat
        scans for tiny `N`, simplify before caching) with zero-complexity fast
        internals in deep modules to avoid flat profiles.
    -   Pair parsers, codecs, normalizers, state machines, or optimized
        refactors with round-trip, idempotency, conservation, or oracle
        fuzz/property checks.

</design_and_architecture>
