---
trigger: model_decision
description: >-
  Use when designing, debugging, or reviewing systems, design or alternatives
  docs, module boundaries, APIs or schemas, rollouts or flags, storage,
  transactions, retries, overload, telemetry, or concurrent code. Skip for local
  edits, simple lookups, and narrow triage or style reviews.
---

<design_and_architecture>

## Boundaries and APIs

-   Before adding caches, flags, or layers, ask what disappears by shifting
    ownership or narrowing contracts.
-   Draft two interfaces with callsites, and cold-read wire schemas and headers
    before server code.
-   Layer orchestration above stable primitives ("Build Above, Not Between").
-   Inject collaborators and read flags once at construction, with self-tuning
    defaults and strict parsers.
-   Parameterize seams by capability over caller identity.
-   Prefer direct calls and one composition root over event buses or reflection.
-   Resolve `a.getB().doThing(...)` by deciding who owns the behavior:
    -   Pass `B` directly when `A` only holds data (Remove Middleman).
    -   Move the operation onto `A` when `A` coordinates the workflow (Hide
        Delegate).
-   Record a 3-part rationale (shortcut, bottleneck, invariant) on hot-path
    workarounds.

## Wire contracts, resource APIs, and storage

-   Separate wire and storage types day one, and isolate V2 schemas behind one
    seam.
-   Preserve unknown schema fields across intermediaries, and split entity
    identity from mutable capability in stateful graphs.
-   Design API Improvement Proposal (AIP) resource APIs with clear ownership and
    state:
    -   Keep one owner per mutable field, pairing `requested_*` inputs with
        `OUTPUT_ONLY` `effective_*` defaults.
    -   Model asynchronous convergence with `reconciling`.
    -   Keep lifecycle `state` `OUTPUT_ONLY`, mutated via transition verbs
        returning `FAILED_PRECONDITION` on invalid transitions.
    -   Split enums by axis with `*_UNSPECIFIED = 0`.
    -   Use `FieldMask` or deltas for updates, opaque pagination day one, and
        ephemeral transport events for retries or tokens.
-   Migrate data at rest over DAO read-path `if` shims, which break batch,
    deletion, data-export, and analytics readers.
-   Enforce `CHECK` and foreign-key constraints, payload limits, and Read ACLs
    day one.
-   Leave missing event timestamps `NULL` instead of `time.Now()`.
-   Gate unrelated migrations with separate booleans over one `protocol_version`
    enum.
-   Verify mixed-version rollouts and partial rollbacks whenever changing wire
    schemas, saved state, or flags.
-   Pair every new rollout flag, dual write, or compatibility shim with a clear
    removal trigger and cleanup plan.

## Transactions, leases, and sweeps

-   Salt or compound hot partition keys, and check secondary index fan-out
    before adding indexes.
-   Derive secondary updates via transactions, an outbox, or reconciliation over
    uncoordinated dual writes.
-   Match replica reads to required freshness instead of assuming async replicas
    reflect recent writes.
-   Serialize multi-writer conflicts through a single owner or merge them
    deterministically instead of wall-clock Last-Write-Wins (LWW).
-   Never rely on Read Committed defaults or `SELECT FOR UPDATE` on empty sets
    for uniqueness, booking, or quota (allows write skew and phantoms):
    -   Use unique constraints, compare-and-swap (CAS) versions, or
        snapshot/serializable transactions.
-   Give crash-prone workflows durable transitions, bounded leases, durable
    caller idempotency IDs, and storage-enforced monotonic fencing tokens when a
    lease guards correctness.
-   Cursor or paginate sweeps over nominal `LIMIT` caps (overflow rows stick
    forever), and propagate deadlines end-to-end with monotonic clocks.

## Overload, telemetry, and concurrency

-   Retry at one layer only, bounded by retry budgets or standard RPC client
    throttling.
-   Budget P99 fan-out amplification, shed expired or low-criticality work at
    admission, and bulkhead slow dependencies.
-   Use canonical status codes with structured payloads, and propagate trace
    context.
-   Check existing dashboards, alerts, and service metrics before changing error
    behavior, status codes, or metric labels.
-   Export one cumulative counter with a bounded enum `status` label (low
    cardinality, zero IDs or PII).
-   Keep locking minimal and predictable:
    -   Default types to thread-compatible, keep critical sections tiny with an
        acyclic lock order, and guard `mutable` caches.
    -   Keep locks off I/O, RPCs, and callbacks.
-   Snapshot or clear member state into locals and invoke callbacks last
    (callbacks may re-enter or destroy `this`).
-   Keep cancellation top-down and unified with deadlines (no self-cancelling
    handles).
-   Tie every spawned worker to one owner, an explicit cancel trigger, and a
    join barrier.
-   Keep executor hops explicit, and prefer lazy over eager asynchronous tasks.

</design_and_architecture>
