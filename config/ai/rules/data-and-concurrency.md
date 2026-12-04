---
trigger: model_decision
description: >-
  Use when designing or modifying storage schemas, sharding, replication,
  transactions, queues or streams, RPC retries or overload protection, Streamz
  or Monarch telemetry, or multithreaded, locked, or async worker code. Hand off
  API/module design to design-and-architecture.md; load
  api-and-data-exemplars.md for concrete storage/contract prototypes. Skip for
  single-threaded local logic, read-only lookups, or when
  cashpw-codebase-critique lenses are loaded.
---

<data_and_concurrency>

## Storage Economics, Sharding, and Replication

-   **Data-model and storage economics**:
    -   Embed self-contained trees read/written together; normalize once
        entities share references.
    -   Enforce schema-on-write and declarative queries on uniform records;
        verify hot predicates hit indexes (pricing index write amp) and keep
        analytical scans off serving stores.
-   **Canonical storage truth and schema limits**:
    -   Migrate persisted data at rest; avoid read-time DAO `if`-shims that
        break batch, Wipeout, Takeout, and analytics readers.
    -   Enforce invariants in schema (`CHECK` or FK constraints) over comments;
        set strict day-1 payload limits and Read ACLs for eventual turndown.
    -   Never fabricate missing upstream event timestamps with `time.Now()`;
        leave them unset/`NULL` so analytics and ordering do not mistake
        ingestion time for event time.
    -   Gate unrelated migrations with separate temporary booleans over one
        `protocol_version` enum; evolve in place before V2 and refuse fake
        compat facades over changed semantics.
-   **Hot-key and scatter-gather cue**:
    -   Partitioned table/stream led by monotonic timestamp, sequential ID, or
        celebrity key → compound/salt keys where scale warrants to avoid
        single-shard hot spots.
    -   Filters on non-partition columns → check secondary indexes for
        cross-partition scatter-gather fan-out.
-   **Dual-write and replica-lag cue**:
    -   Primary store + cache/index/stream writes → derive via transaction,
        outbox, or reconciliation so partial failures cannot drift.
    -   Editable/causal reads hitting async replicas or caches → match routing
        to freshness (read-your-own-writes, monotonic reads, causal prefix).
    -   Wall-clock multi-writer conflicts → serialize via one owner or merge
        deterministically over silent Last-Write-Wins (LWW) drops.

## Transactions, Leases, and Crash Recovery

-   **Isolation and phantom cue**:
    -   Shared updates, absence checks (uniqueness, booking, quota), or
        multi-table/object writes → verify engine isolation over
        `Read Committed` defaults or `SELECT FOR UPDATE` on empty sets.
    -   Guard with atomic updates, unique constraints, compare-and-swap (CAS)
        versions, or snapshot/serializable transactions against lost updates,
        dirty writes, read skew, write skew, and phantoms.
-   **Crash-recovery and fencing cue**:
    -   Crash-prone multi-step workflows → require durable transitions, bounded
        leases, and idempotent resume/cleanup.
    -   Correctness lock/lease (not efficiency-only) → issue monotonic fencing
        tokens enforced at storage so pauses cannot cause zombie writes.
-   **End-to-end dedup and audit cue**:
    -   Timed-out RPCs have unknown outcomes across hops → carry caller
        idempotency IDs to durable storage over trusting transport/broker
        "exactly-once".
    -   Use compensating actions when global sync constraints are too costly,
        add reconciliation audits on multi-store pipelines, propagate deadlines
        end-to-end, use monotonic clocks for durations, and order with logical
        versions.
    -   Never put a nominal `LIMIT` on reconciliation sweeps over active or
        stuck runs (overflow rows stay stuck forever); bound batch work per
        iteration via pagination/cursoring instead of truncating the sweep.

## Overload Survival, Errors, and Telemetry

-   **Overload, tail-amplification, and bulkhead cue**:
    -   Variable RPC traffic → bound retries with retry budgets or client
        throttling, retry at one layer only, and prefer standard Stubby
        throttling over custom throttlers.
    -   Backend fan-out → budget p99 tail amplification, shed
        expired/low-criticality work at admission, and bulkhead optional/slow
        deps off critical pools.
-   **Canonical error space**: Use canonical cross-boundary status codes plus
    structured proto payloads over custom per-service error enums.
-   **Metric-shape and cardinality cue**:
    -   Service outcomes → prefer one cumulative counter with a bounded enum
        `status` label (< 5,000 cells/target, zero IDs/PII) over split
        count/error metrics.
    -   Keep high-cardinality IDs in logs or traces, and preserve trace context
        across callbacks and queues.

## In-Process Concurrency and Worker Lifecycles

-   **Lock-scope and worker-lifecycle cue**:
    -   Default types to thread-compatible; keep critical sections tiny with an
        acyclic lock order, keep locks off I/O, RPCs, and callbacks, and guard
        `mutable` caches.
    -   Tie every spawned worker to one owner, an explicit cancellation trigger,
        and a join barrier before teardown.
-   **Cancellation, async execution, and re-entrant callbacks**:
    -   Keep cancellation strictly top-down (caller to callee) and unified with
        deadlines; avoid self-cancel handles.
    -   Avoid hidden executor hops, and prefer lazy over eager async tasks.
    -   Assume callbacks may re-enter or destroy the owner; snapshot or clear
        member state first and invoke callbacks last.

</data_and_concurrency>
