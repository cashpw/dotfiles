---
trigger: model_decision
description: >-
  Use when designing systems, drafting design or alternatives docs, refactoring
  module boundaries, evolving shared APIs or schemas, or shaping error
  contracts. Hand off storage, distributed state, concurrency, overload, and
  telemetry to data-and-concurrency.md; load api-and-data-exemplars.md for
  concrete API/data prototypes. Skip when cashpw-codebase-critique lenses are
  loaded.
---

<design_and_architecture>

## Reframing, tradeoffs, and depth

### Problem framing and early validation

-   Ask what disappears by shifting ownership, narrowing the contract, or
    dropping variants before adding a cache, flag, or layer.
-   State priority order across competing goals, check whether an option is
    strictly dominated, and record downsides alongside revisit triggers.
-   Draft a couple of short candidate interfaces with realistic callsites
    centered on a few core concepts before locking a schema, API, or module:
    -   Simplify the design if a straightforward in-memory implementation feels
        heavy to build.
    -   Audit `.proto` definitions and headers cold before reading server code.

### Stability, collaborators, and configuration

-   Separate stable, specifiable sub-problems from volatile policy, and keep
    stable solvers out of framework callbacks.
-   Layer orchestration and one-way derived views above stable primitives
    ("Build Above, Not Between") instead of building a central bidirectional
    solver.
-   Keep object lifetimes and domain models focused:
    -   Inject lifetime collaborators and read runtime flags once at
        construction so instances do not tear mid-lifetime.
    -   Pass per-call inputs to methods instead of storing them on the object.
    -   Model slow-moving core domain nouns instead of narrow task-specific
        methods or catch-all bags.
    -   Separate interleaved policy, time, and ordering logic only when today's
        interface shrinks, skipping speculative hooks.
-   Pull complexity down with self-tuning defaults instead of punting choices to
    configuration:
    -   Expose knobs only for caller policy or single-site kill switches with
        retirement rules.
    -   Keep parsers strict without dialect knobs or silent coercions, and allow
        serializer options only for forms every conformant parser accepts.

## Boundaries, contracts, and evolution

### Seams, call tracing, and delegation

-   Keep module seams honest and concrete:
    -   Merge helpers that always change together.
    -   Pull single-caller branches out of shared code, leaving uniform
        dispatchers intact.
    -   Parameterize seams by capability (`enable_mtu_check`) rather than caller
        identity (`is_product_x`).
    -   Inject fakes through constructors or package seams rather than test-only
        hooks.
-   Prefer direct calls, typed dispatch tables, and one composition root over
    stringly-typed event buses, reflection dispatch, or import-time
    self-registration to preserve static backwards call tracing.
-   Resolve chained calls (`a.getB().doThing(...)`) by deciding who owns the
    behavior:
    -   Pass `B` directly when `A` only holds data (Remove Middleman).
    -   Move the operation onto `A` when `A` coordinates the workflow (Hide
        Delegate).

### Wire contracts, encapsulation, and handles

-   Separate wire and storage types from day one, keeping database row IDs and
    refactorable source or package names off the wire.
-   Isolate V2 cutovers behind a single seam.
-   Extend types with high fan-in through separate targets rather than splicing
    into core generated files, and refuse untyped string bags as escape hatches.
-   Keep semantics strong for clients yet loose for future implementations:
    -   Hide struct layout, map iteration order, and raw downstream errors
        behind opaque interfaces with explicit non-API bounds.
-   Split entity identity (an ID or handle) from mutable capability in stateful
    graphs so concurrent and read-only views do not rely on unenforced `const`
    discipline.

### Resources, events, and boundary health

-   Design resource schemas with clear ownership and explicit state:
    -   Keep one owner per mutable field, using `OUTPUT_ONLY` `effective_*`
        fields for dynamic defaults.
    -   Model asynchronous convergence with `reconciling`.
    -   Expose `OUTPUT_ONLY` lifecycle `state` mutated through transition verbs
        that fail with `FAILED_PRECONDITION` on invalid transitions.
    -   Prefer `*_UNSPECIFIED = 0` enums over booleans, and split independent
        axes into separate enums.
-   Shape updates, pagination, and transport events for safe evolution:
    -   Keep retries and tokens that must not drift from canonical state in
        ephemeral transport events rather than in persisted state.
    -   Ship finite pagination with opaque tokens from day one.
    -   Prefer `FieldMask`, delta operations, and repeated messages over
        wholesale replacement.
-   Reshape the shared seam when misplaced boundaries show up as change
    amplification, hidden load, contracts that are hard to summarize, or small
    clean changes repeatedly accreting around one mechanism.
-   Use one precise name per concept, and comment only non-obvious contracts,
    units, bounds, invariants, and rationale:
    -   Document the three-part rationale on hot-path tricks or workarounds (the
        tempting shortcut, the runtime or physical bottleneck it hits, and the
        invariant the guard protects) so future maintainers keep the guard
        intact.

## State space, errors, and performance

### State space and error boundaries

-   Shrink the set of legal states rather than growing test matrices:
    -   Represent absent or unknown values explicitly instead of overloading
        zero or empty values, reserving sentinels for values callers cannot
        supply and logic cannot produce.
    -   Skip excessive type wrappers or runtime checks that add more complexity
        than the bugs they prevent.
-   Keep error behavior predictable and branches shallow:
    -   Make benign edge calls total and idempotent.
    -   Mask bounded, recoverable transient errors at a single boundary while
        keeping permanent faults loud.
    -   Replace empty, first, or last special-case guards and flag matrices with
        half-open ranges, identity values, or closed variants.
-   Check invariants at both write or encode and read or decode boundaries:
    -   Return contextual errors paired with bounded anomaly counters on serving
        paths.
    -   Reserve fail-fast exits for startup or offline jobs and crash assertions
        for tests, following language crash-safety rules.

### Performance and verification

-   Keep public APIs clean while putting low-overhead fast paths inside deep
    modules so cost does not smear across many small wrappers:
    -   Estimate peak input scale up front.
    -   Offer bulk APIs where single-item calls would create N+1 round trips.
    -   Prefer flat scans over heavy indexes for small collections, and simplify
        work before adding caches.
-   Pair parsers, codecs, normalizers, state machines, and optimized refactors
    with round-trip, idempotency, conservation, or oracle fuzz and property
    checks.

</design_and_architecture>
