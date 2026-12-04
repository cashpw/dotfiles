# Data and Distributed Systems Lens

Load alongside Critique Rubric when `codebase-map.md` shows storage, caches,
RPCs, async queues, concurrency, locking, telemetry, or multi-step stateful
workflows. Leave auth, RPC access control, Datapol, Wipeout, and PII checks to
the Security and Privacy Lens, and leave hot-path CPU, memory, cache-OOM, lock
contention, and latency profiling cliffs to the Performance and Efficiency Lens.
Report concrete failure paths grounded in source and emit `"None"` when clean.

## Storage Economics, Partitioning, and Dataflow

-   **Data-model locality and schema fit**: Flag embedded blobs storing
    many-to-many shared entities, untyped JSON bags holding uniform records, or
    normalized joins breaking hot single-entity read locality.
-   **Index write tax and OLTP/OLAP isolation**: Flag hot serving queries
    missing indexes, excessive secondary indexes inflating write amplification,
    or bulk analytical scans running directly against live serving stores.
-   **Hot-key skew and scatter-gather queries**: Flag growing partitioned tables
    or streams keyed by monotonic timestamps, sequential IDs, or celebrity
    entities, and non-partition secondary index queries that fan out across
    every shard.
-   **Stream windowing and replayability**: On streaming or derived-data
    pipelines, flag processing-time windows where late stragglers corrupt
    event-time results, or stateful derived views that cannot be replayed
    deterministically from an authoritative log.
-   **Canonical storage truth, schema invariants, and day-1 limits**:
    -   Flag read-time DAO `if`-shims papering over unmigrated persisted rows
        (silently breaking batch, analytics, and offline Wipeout or Takeout
        readers) instead of migrating data at rest.
    -   Flag invariants enforced only in comments instead of schema `CHECK` or
        foreign-key constraints, and missing day-1 payload size limits.
-   **Evolution coupling and cross-domain orchestration**:
    -   Flag monolithic `protocol_version` enums coupling unrelated migrations
        instead of independent temporary per-migration booleans, because bundled
        versions block independent rollback.
    -   Flag central two-way sync coordinators spanning unrelated domains where
        one-way derived views over stable primitives would avoid circular state
        drift.
    -   Flag V2 compatibility wrappers that preserve legacy signatures while
        silently changing semantics for old callers.

## Derived-Data Drift, Isolation, and Replication

-   **Uncoordinated dual writes**: Handlers writing to a primary store plus a
    cache, index, or topic without a transaction, outbox, or reconciliation path
    leave derived state permanently drifted on partial failure.
-   **Weak isolation, phantoms, and DB default lies**:
    -   Flag plain read-modify-write loops and multi-object writes missing
        atomic updates, compare-and-swap (CAS) versions, or serializable
        isolation (lost updates and dirty writes).
    -   Flag check-then-act paths checking row absence (`SELECT FOR UPDATE` on
        empty sets) or multi-table reads trusting `Read Committed` defaults
        without unique constraints or snapshot/serializable transactions (write
        skew, phantoms, and read skew).
-   **Replication lag and silent LWW drops**:
    -   Flag user-editable or causally linked flows reading from async replicas
        or stale caches without read-your-own-writes, monotonic, or
        causal-prefix guarantees.
    -   Flag multi-writer state resolving conflicts via wall-clock
        Last-Write-Wins (LWW) when silent drops corrupt state instead of
        serializing through one owner or merging deterministically.

## Partial Failures, Overload, Leases, and Auditing

-   **End-to-end caller idempotency and auditing**:
    -   Flag retried mutations minting fresh IDs in middle tiers or trusting
        transport or broker "exactly-once" instead of carrying caller-originated
        idempotency IDs to the final durable store.
    -   Flag durable multi-store pipelines lacking compensating actions or
        automated invariant and reconciliation audits.
-   **Fleet overload, retry budgets, and bulkheads**:
    -   Flag automated retries lacking global retry budgets or client-side
        throttling, or stacked retries across multiple layers that sustain
        metastable overload.
    -   Flag missing end-to-end deadlines, absent admission-control load
        shedding for expired or low-criticality work, and optional or slow
        dependencies sharing critical pools without bulkheads.
-   **Mid-flight crash recovery and fencing tokens**:
    -   Flag multi-step stateful workflows without durable state transitions,
        bounded leases, and idempotent resumption or cleanup.
    -   Flag correctness leases lacking monotonic fencing tokens enforced at the
        storage layer (unsafe across process pauses or network delays).
-   **Wall-clock fragility**: Timeouts, leases, or cross-host ordering tied to
    wall clocks instead of monotonic durations or logical versions break under
    clock drift.

## In-Process Concurrency, Telemetry, and Error Contracts

-   **Lock scope, ordering, and worker lifecycles**:
    -   Flag locks held across I/O, RPCs, or external callbacks, which stall
        peer threads or trigger re-entrant deadlocks.
    -   Flag undocumented or inconsistent lock acquisition order across call
        paths, risking deadlocks under concurrent load.
    -   Flag unnecessary internal mutexes on thread-compatible types or
        unguarded `mutable` caches accessed across threads without
        synchronization.
    -   Flag spawned background workers lacking a single owner, explicit
        cancellation trigger, and join barrier before teardown.
-   **Cancellation flow, executor hops, and hostile callbacks**:
    -   Flag reverse or self-cancellation paths that break top-down
        caller-to-callee cancellation and deadline propagation, leaving orphaned
        work running after callers time out.
    -   Flag hidden thread-pool or executor hops that obscure where work runs or
        drop caller context.
    -   Flag eager background tasks started before work is needed when lazy
        execution avoids surprise side effects on errors.
    -   Flag user callbacks invoked before member state is cleared or
        snapshotted, exposing re-entrancy or synchronous-destruction
        use-after-free bugs.
-   **Observability hygiene and cardinality traps**:
    -   Flag silent fallbacks or dropped work with no outcome counter, which
        hides partial outages from alerts.
    -   Flag metric labels containing high-cardinality IDs (> 5,000 cells per
        target), which exhausts telemetry memory and quota.
    -   Flag split count and error metrics where a single `status`-labeled
        counter simplifies error-rate queries.
    -   Flag dropped trace context across async hops, which breaks end-to-end
        distributed traces.
    -   Flag leaf libraries logging `ERROR` alongside returned errors, which
        double-reports faults and obscures caller ownership.
-   **Unbounded queues, batches, recursion, and fan-out**: Queues, batches,
    recursion, and concurrent fan-out without explicit caps exhaust workers or
    cause backpressure collapse under skewed input or slow dependencies.
-   **Blind status forwarding and custom error enums**:
    -   Flag pass-through RPC errors forwarded without boundary translation,
        which misattributes fault or breaks retry semantics; consult
        `evaluating-rpc-error-codes`.
    -   Flag custom per-service error enums duplicating canonical cross-boundary
        status codes and structured payloads.
-   **Wire-schema lock-in and unknown-field loss**:
    -   Flag external wire protos threaded through domain logic or reused proto
        tags that block independent schema evolution; consult `proto-style`.
    -   Flag rigid message shapes coupling internal code directly to storage
        layouts.
    -   Flag read-decode-modify-reencode paths that drop unknown fields across
        persisted records or message hops, breaking forward compatibility.
