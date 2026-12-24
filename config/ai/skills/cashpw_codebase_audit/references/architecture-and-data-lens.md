# Architecture and data lens

Load with Critique Rubric (and `programming.md`) when `codebase-map.md` shows
shared APIs, public schemas/headers, storage, caches, RPCs, queues, concurrency,
telemetry, or stateful workflows. Cold-read schemas and headers first. Defer
hot-path allocations, lock contention, blocking callbacks, and I/O cliffs to
[Performance and Efficiency Lens](performance-and-efficiency-lens.md). Report
verified source flaws; emit `"None"` when clean.

## API coupling, testability, and error ergonomics

-   Run a falsifiable change-ripple probe: pick one schema or policy shift and
    count co-changing modules to expose leaking internals.
-   Apply the in-memory fake litmus test: flag shared APIs too coupled to
    backend internals for a simple fake, and test-only public setters or hooks.
-   Flag `_light` reimplementation forks as shared-API bloat alarms, plus
    dialect/coercion parser knobs and non-standard serializer knobs.
-   Keep domain boundaries clean:
    -   Flag stable solvers buried inside volatile framework callbacks.
    -   Flag constructors taking per-call work or methods taking lifetime
        collaborators.
    -   Flag narrow feature methods or catch-all bags over core domain nouns.
-   Flag asymmetric invariants checked on only one side of write/encode and
    read/decode.
-   Flag callers repeating benign edge checks, retries, or error translation
    over total benign calls, owning-boundary transient masking, or centralized
    error aggregation keeping permanent faults loud.
-   Flag `if (empty)`, `if (first)`, or `if (last)` sprawl replaceable by
    half-open ranges, identity values, or closed variants.

## Wire evolution and package dependency traps

-   Flag durable wires persisting internal DB row IDs or refactorable
    source/package names (`type_url`, `full_name()`).
-   Flag extensions spliced into core generated targets instead of separate
    files, and untyped string bags acting as cross-team control flow.
-   Flag shared wire/storage types, or exposed struct layouts, map iteration
    order, and raw error strings lacking opaque non-API boundaries.
-   Flag dual-writer resource fields missing `OUTPUT_ONLY` `effective_*`/
    `reconciling`, client-writable lifecycle `state` lacking transition verbs,
    unbounded `List` APIs, wholesale overwrites missing `FieldMask`, and
    read-modify-re-encode paths dropping unknown fields.

## Storage locality, indexing, streams, and recovery

-   Flag poor locality: embedded blobs for M:N entities, untyped JSON bags for
    uniform records, or joins breaking hot single-entity reads.
-   Flag missing serving indexes, excessive secondary-index write amplification,
    bulk analytical scans on live OLTP stores, hot-key skew, and scatter-gather
    index queries.
-   Flag streaming processing-time windows corrupted by late stragglers, and
    derived views unable to replay deterministically from an authoritative log.
-   Flag DAO read-path `if` shims over migrating rows at rest, monolithic
    `protocol_version` enums, and V2 compatibility wrappers changing semantics
    silently.
-   Flag bidirectional sync coordinators where one-way derived views avoid
    circular drift, and uncoordinated dual writes lacking a transaction, outbox,
    or reconciliation.
-   Flag `Read Committed` defaults or `SELECT FOR UPDATE` on empty sets allowing
    write skew, phantoms, or lost updates without unique constraints,
    compare-and-swap (CAS), or snapshot/serializable isolation.
-   Flag editable/causal reads on async replicas lacking freshness guarantees,
    and multi-writer wall-clock Last-Write-Wins (LWW).
-   Flag middle-tier minted retry IDs over caller-originated idempotency IDs,
    and multi-store pipelines lacking compensating actions or automated
    reconciliation audits.
-   Flag workflows missing durable transitions, bounded leases, or
    storage-enforced monotonic fencing tokens, and reconciliation sweeps capped
    by nominal `LIMIT` instead of paginated cursor sweeps.

## In-process concurrency, overload, and telemetry

-   Flag unnecessary internal mutexes on thread-compatible types and unguarded
    `mutable` caches.
-   Flag caller-held external locks, hand-synced parallel containers, locks held
    across I/O or callbacks, and undocumented lock order.
-   Flag hidden thread-pool or executor hops obscuring execution context or
    dropping caller context.
-   Flag spawned workers lacking a single owner, cancel trigger, and join
    barrier, and callbacks invoked before snapshotting member state.
-   Flag stacked multi-layer retries, missing bulkheads, high-cardinality metric
    labels, and untranslated raw RPC errors.
