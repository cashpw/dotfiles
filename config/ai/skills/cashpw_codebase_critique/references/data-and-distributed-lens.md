# Data and distributed systems lens

Load alongside Critique Rubric when `codebase-map.md` shows storage, caches,
RPCs, async queues, concurrency, locking, telemetry, or multi-step stateful
workflows. Leave auth, RPC access control, privacy annotations, data retention,
and PII checks to dedicated security and privacy reviews, and leave hot-path
CPU, memory, cache out-of-memory failures, lock contention, and latency
profiling cliffs to the Performance and Efficiency Lens. Report concrete failure
paths grounded in source and emit `"None"` when clean.

## Storage economics, partitioning, and dataflow

### Locality, indexing, and partitioning

-   Flag poor data-model locality and schema fit: embedded blobs storing
    many-to-many shared entities, untyped JSON bags holding uniform records, or
    normalized joins breaking hot single-entity read locality.
-   Flag missing serving indexes, excessive secondary indexes creating write
    amplification, or bulk analytical scans running directly against live OLTP
    serving stores.
-   Flag hot-key skew and scatter-gather queries: growing partitioned tables or
    streams keyed by monotonic timestamps, sequential IDs, or celebrity
    entities, and non-partition secondary index queries that fan out across
    every shard.

### Streams, canonical truth, and schema evolution

-   Flag streaming or derived-data pipelines using processing-time windows where
    late stragglers corrupt event-time results, or stateful derived views that
    cannot be replayed deterministically from an authoritative log.
-   Keep persisted storage canonical and bounded from day one:
    -   Flag `if` shims in the DAO read path papering over unmigrated persisted
        rows (silently breaking batch, analytics, and offline deletion or export
        readers) instead of migrating data at rest.
    -   Flag invariants enforced only in comments instead of schema `CHECK` or
        foreign-key constraints, and missing day-1 payload size limits.
-   Avoid coupled migrations and bidirectional sync drift:
    -   Flag monolithic `protocol_version` enums coupling unrelated migrations
        instead of independent temporary per-migration booleans, because bundled
        versions block independent rollback.
    -   Flag central two-way sync coordinators spanning unrelated domains where
        one-way derived views over stable primitives would avoid circular state
        drift.
    -   Flag V2 compatibility wrappers that preserve legacy signatures while
        silently changing semantics for old callers.

## Derived-data drift, isolation, and replication

-   Flag uncoordinated dual writes where handlers write to a primary store plus
    a cache, index, or topic without a transaction, outbox, or reconciliation
    path, leaving derived state permanently drifted on partial failure.
-   Check isolation guarantees rather than trusting weak database defaults:
    -   Flag plain read-modify-write loops and multi-object writes missing
        atomic updates, compare-and-swap (CAS) versions, or serializable
        isolation (lost updates and dirty writes).
    -   Flag check-then-act paths checking row absence (`SELECT FOR UPDATE` on
        empty sets) or multi-table reads trusting `Read Committed` defaults
        without unique constraints or snapshot/serializable transactions (write
        skew, phantoms, and read skew).
-   Guard against replication lag and silent Last-Write-Wins (LWW) drops:
    -   Flag user-editable or causally linked flows reading from async replicas
        or stale caches without read-your-own-writes, monotonic, or
        causal-prefix guarantees.
    -   Flag multi-writer state resolving conflicts via wall-clock LWW when
        silent drops corrupt state instead of serializing through one owner or
        merging deterministically.

## Partial failures, overload, leases, and auditing

-   Require end-to-end caller idempotency and reconciliation audits:
    -   Flag retried mutations minting fresh IDs in middle tiers or trusting
        transport or broker "exactly-once" instead of carrying caller-originated
        idempotency IDs to the final durable store.
    -   Flag durable multi-store pipelines lacking compensating actions or
        automated invariant and reconciliation audits.
-   Protect fleets against overload and retry amplification:
    -   Flag automated retries lacking global retry budgets or client-side
        throttling, or stacked retries across multiple layers that sustain
        metastable overload.
    -   Flag missing end-to-end deadlines, absent admission-control load
        shedding for expired or low-criticality work, and optional or slow
        dependencies sharing critical pools without bulkheads.
-   Verify mid-flight crash recovery and fencing tokens:
    -   Flag multi-step stateful workflows without durable state transitions,
        bounded leases, and idempotent resumption or cleanup.
    -   Flag correctness leases lacking monotonic fencing tokens enforced at the
        storage layer (unsafe across process pauses or network delays).
-   Flag timeouts, leases, or cross-host ordering tied to wall clocks instead of
    monotonic durations or logical versions, which break under clock drift.

## In-process concurrency, telemetry, and error contracts

### Locks, workers, cancellation, and callbacks

-   Verify lock scope, ordering, and background worker lifecycles:
    -   Flag locks held across I/O, RPCs, or external callbacks, which stall
        peer threads or trigger re-entrant deadlocks.
    -   Flag undocumented or inconsistent lock acquisition order across call
        paths, risking deadlocks under concurrent load.
    -   Flag unnecessary internal mutexes on thread-compatible types or
        unguarded `mutable` caches accessed across threads without
        synchronization.
    -   Flag spawned background workers lacking a single owner, explicit
        cancellation trigger, and join barrier before teardown.
-   Check cancellation propagation, executor hops, and callback safety:
    -   Flag reverse or self-cancellation paths that break top-down cancellation
        and deadline propagation from caller to callee, leaving orphaned work
        running after callers time out.
    -   Flag hidden thread-pool or executor hops that obscure where work runs or
        drop caller context.
    -   Flag eager background tasks started before work is needed when lazy
        execution avoids surprise side effects on errors.
    -   Flag user callbacks invoked before member state is cleared or
        snapshotted, exposing re-entrancy or use-after-free bugs caused by
        synchronous destruction.
-   Flag unbounded queues, batches, recursion, and concurrent fan-out lacking
    explicit caps, which exhaust workers or cause backpressure collapse under
    skewed input or slow dependencies.

### Telemetry, error contracts, and wire schemas

-   Audit observability hygiene and cardinality traps:
    -   Flag silent fallbacks or dropped work with no outcome counter, which
        hides partial outages from alerts.
    -   Flag metric labels containing high-cardinality IDs (for example: user,
        request, or entity IDs that create unbounded time-series cardinality and
        exhaust telemetry memory).
    -   Flag split count and error metrics where a single counter labeled by
        `status` simplifies error-rate queries.
    -   Flag dropped trace context across async hops, which breaks end-to-end
        distributed traces.
    -   Flag leaf libraries logging `ERROR` alongside returned errors, which
        double-reports faults and obscures caller ownership.
-   Check RPC status translation and canonical error types:
    -   Flag pass-through RPC errors forwarded without boundary translation,
        which misattributes fault or breaks retry semantics.
    -   Flag custom per-service error enums duplicating canonical cross-boundary
        status codes and structured payloads.
-   Prevent wire-schema lock-in and unknown-field loss:
    -   Flag external wire protos threaded through domain logic or reused proto
        tags that block independent schema evolution.
    -   Flag rigid message shapes coupling internal code directly to storage
        layouts.
    -   Flag paths that read, decode, modify, and re-encode records while
        dropping unknown fields across persisted records or message hops,
        breaking forward compatibility.
