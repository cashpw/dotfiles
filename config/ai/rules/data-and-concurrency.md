---
trigger: model_decision
description: >-
  Use when designing or modifying storage schemas, sharding, replication,
  transactions, queues or streams, RPC retries or overload protection, metrics
  telemetry, or multithreaded, locked, or async worker code. Hand off API/module
  design to design-and-architecture.md; load api-and-data-exemplars.md for
  concrete storage/contract prototypes. Skip for single-threaded local logic,
  read-only lookups, or when cashpw-codebase-critique lenses are loaded.
---

<data_and_concurrency>

## Storage economics, sharding, and replication

### Data models and indexing

-   Embed self-contained trees that are read and written together, and normalize
    once entities share references.
-   Enforce schema-on-write and declarative queries on uniform records:
    -   Verify hot predicates hit indexes while pricing index write
        amplification.
    -   Keep analytical scans off serving stores.

### Canonical storage and schema evolution

-   Migrate persisted data at rest rather than adding `if` shims in the DAO read
    path that break batch, deletion, data-export, and analytics readers.
-   Enforce invariants in schema (`CHECK` or foreign-key constraints) instead of
    comments, and set strict day-one payload limits and Read ACLs for eventual
    turndown.
-   Leave missing upstream event timestamps unset or `NULL` instead of
    fabricating them with `time.Now()` so analytics and ordering do not mistake
    ingestion time for event time.
-   Gate unrelated migrations with separate temporary booleans instead of one
    `protocol_version` enum:
    -   Evolve schemas in place before introducing V2, and refuse fake
        compatibility facades over changed semantics.

### Sharding, dual writes, and replica lag

-   Compound or salt partition keys where scale warrants if a table or stream
    leads with a monotonic timestamp, sequential ID, or celebrity key, avoiding
    single-shard hot spots.
-   Check secondary indexes for fan-out that scatters queries across partitions
    when queries filter on non-partition columns.
-   Derive secondary updates via transactions, an outbox, or reconciliation when
    writes touch a primary store alongside caches, indexes, or streams so
    partial failures cannot drift.
-   Match read routing to required freshness (read-your-own-writes, monotonic
    reads, or causal prefix) when editable or causal reads hit asynchronous
    replicas or caches.
-   Serialize multi-writer conflicts through a single owner or merge them
    deterministically instead of relying on wall-clock Last-Write-Wins (LWW),
    which silently drops updates.

## Transactions, leases, and crash recovery

### Isolation and concurrency anomalies

-   Verify engine isolation on shared updates, absence checks (uniqueness,
    booking, or quota), and multi-table or multi-object writes instead of
    relying on Read Committed defaults or `SELECT FOR UPDATE` on empty sets.
-   Use atomic updates, unique constraints, compare-and-swap (CAS) versions, or
    snapshot and serializable transactions to prevent lost updates, dirty
    writes, read skew, write skew, and phantoms.

### Crash recovery and fencing

-   Give crash-prone multi-step workflows durable state transitions, bounded
    leases, and idempotent resume and cleanup.
-   Issue monotonic fencing tokens enforced at storage whenever a lock or lease
    protects correctness rather than efficiency alone, so process pauses cannot
    cause zombie writes.

### End-to-end deduplication and sweeps

-   Carry caller idempotency IDs to durable storage instead of trusting
    transport or broker "exactly-once" delivery, because timed-out RPCs have
    unknown outcomes across hops.
-   Use compensating actions when global synchronous constraints are too costly,
    and add reconciliation audits on multi-store pipelines.
-   Propagate deadlines end-to-end, use monotonic clocks for durations, and
    order state changes with logical versions.
-   Paginate or cursor reconciliation sweeps over active or stuck runs to bound
    batch work per iteration instead of capping the query with a nominal
    `LIMIT`:
    -   Truncating a sweep with a nominal `LIMIT` leaves overflow rows stuck
        forever.

## Overload survival, errors, and telemetry

-   Protect variable RPC traffic from retry storms:
    -   Bound retries with retry budgets or client throttling, and retry at one
        layer only.
    -   Prefer standard RPC client throttling over custom throttlers.
-   Bound backend fan-out damage:
    -   Budget P99 tail amplification across fan-out hops.
    -   Shed expired or low-criticality work at admission.
    -   Bulkhead optional or slow dependencies off critical pools.
-   Use canonical cross-boundary status codes paired with structured proto
    payloads instead of custom per-service error enums.
-   Keep metrics low-cardinality and traces connected:
    -   Prefer one cumulative counter for service outcomes with a bounded enum
        `status` label (low cardinality, zero IDs or PII) over split count and
        error metrics.
    -   Keep high-cardinality IDs in logs or traces, and preserve trace context
        across callbacks and queues.

## In-process concurrency and worker lifecycles

-   Keep locking minimal and predictable:
    -   Default types to thread-compatible, keep critical sections tiny with an
        acyclic lock order, and guard `mutable` caches.
    -   Keep locks off I/O, RPCs, and callbacks.
-   Tie every spawned worker to one owner, an explicit cancellation trigger, and
    a join barrier before teardown.
-   Keep cancellation strictly top-down (caller to callee) and unified with
    deadlines, avoiding handles that cancel themselves.
-   Keep executor hops explicit and prefer lazy over eager asynchronous tasks.
-   Snapshot or clear member state first and invoke callbacks last, because
    callbacks may re-enter or destroy the owner.

</data_and_concurrency>
