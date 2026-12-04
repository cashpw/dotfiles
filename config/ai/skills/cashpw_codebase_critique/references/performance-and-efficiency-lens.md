# Performance and Efficiency Lens

Load alongside Critique Rubric only when `codebase-map.md` shows hot serving or
data-pipeline paths, fan-out latency sensitivity, memory-pressure risk, or
user-supplied profiles or benchmarks. Leave storage isolation, blocking I/O or
RPCs under locks, lock-ordering correctness, retry budgets, bulkheads, and
unbounded queue or fan-out availability collapse to the Data and Distributed
Systems Lens. Report concrete hot-path cliffs grounded in source or profiles,
and emit `"None"` when clean or on cold paths.

## Evidence Discipline and Cold-Path Silence

-   **Cold-path silence rule**: Skip low-QPS CLIs, one-shot admin scripts,
    config generators, and developer or agent tooling unless `codebase-map.md`
    or user evidence shows real latency drag (such as multi-second startup or
    loop stalls blocking humans or agents) or unbounded memory growth; emit
    `"None"` instead of flagging cold-path micro-optimizations.
-   **Scope findings to `{target_dir}` and its API seam**: Keep primary findings
    inside `{target_dir}` and its boundary contracts; omit out-of-package 1-hop
    caller flaws or tuck them into Agent Details.
-   **Separate profile-verified hotspots from static cliffs**: Tag every finding
    as either **Profile-Verified** (backed by supplied CPU or heap profiles,
    benchmarks, Dapper traces, or load-test numbers) or **Static Structural
    Cliff** (an algorithmic, allocation, lock-stall, or fan-out pattern verified
    in hot-path source that either degrades nonlinearly under real traffic or
    multiplies expensive per-item work, such as heap proto allocation, full
    copies, or RPCs, across an inner per-edge or per-element hot loop).
-   **Skip unmeasured micro-optimizations**: Avoid flagging minor
    constant-factor tweaks, speculative caches, or micro-level code motion
    unless profile data proves they dominate serving CPU or latency.

## Hot-Path C++ Serving and Memory Cliffs

-   **Proto deep-copy, re-parse, and heavy client churn**:
    -   Flag full protobuf copies (`CopyFrom`, by-value proto passing),
        serialize-then-parse round trips, or repeated regex, textproto, or
        config parsing inside per-request or per-edge hot loops instead of const
        references, views, or pre-parsed immutable snapshots.
    -   Flag per-request construction of heavy reusable objects (such as Stubby
        or Spanner clients, RPC channels, or compiled `RE2` instances) inside
        serving handlers instead of sharing initialized instances across
        requests.
-   **Missing `proto2::Arena` allocation on request-scoped graphs**:
    -   Flag high-QPS C++ handlers allocating large trees of short-lived protos
        directly on the heap (`new`, `std::make_unique`, or stack temporaries
        merged into arena protos) instead of a request-scoped `proto2::Arena`,
        which causes allocator contention and silent cross-arena deep copies.
-   **Container churn and missing `reserve()`**:
    -   Flag pointer-chasing containers (`std::map`, `std::set`,
        `std::unordered_map`) in hot lookup loops where `absl::flat_hash_map`,
        `absl::flat_hash_set`, or sorted contiguous vectors fit without
        pointer-stability needs.
    -   Flag hot-loop `std::vector` or hash-table construction omitting
        `reserve()` when size bounds are known, causing repeated reallocations
        and rehashes.
-   **Quadratic scans and unbounded full-set loads**:
    -   Flag nested `O(N^2)` loops over growing collections (such as route
        segments, guidance steps, or candidate sets) that turn traffic or graph
        growth into CPU spikes.
    -   Flag serving handlers loading entire tables, graphs, or result sets into
        memory without pagination or tight bounds.
-   **Unbounded in-memory caches and OOM cliffs**:
    -   Flag process-local caches, memo tables, or per-key maps lacking strict
        entry or byte limits and eviction policies (especially when keyed by
        request inputs), risking gradual memory leaks or sudden OOM kills under
        skewed traffic.
-   **Hot-loop logging and formatting tax**:
    -   Flag unconditional `LOG` or `VLOG` formatting, `DebugString()` on large
        protos, or eager string assembly inside tight serving loops that burn
        CPU even when logs are filtered out.

## Lock Contention and Tail-Latency Stalls

-   **Synchronous config or data reloads under exclusive writer locks**:
    -   Flag hot serving paths sharing an `absl::Mutex` (`ReaderMutexLock` and
        `WriterMutexLock`) where periodic reloads parse or rebuild configs,
        maps, or models while holding the exclusive writer lock, stalling p99
        tail latency across all reader threads instead of building off-lock and
        swapping an immutable snapshot.
-   **Hot global lock and atomic contention**:
    -   Flag single process-wide mutexes, contended atomics, or unsharded shared
        caches touched per request or inner-loop step instead of sharded
        buckets, thread-local counters, or lock-free immutable reads.
-   **Blocking work on serving threads**:
    -   Flag synchronous disk or `/cns` reads, blocking RPCs, heavy compression,
        or batch post-processing running inline on Stubby, Fiber, or
        EventManager callback threads, where blocking work starves sibling
        fibers and inflates p99 tail latency.

## RPC Fan-Out Latency and Fleet Cost Drivers

-   **N+1 RPC and storage loops**:
    -   Flag per-item RPC or database calls inside request loops that multiply
        round-trip latency and backend QPS instead of batching, prefetching, or
        pushing lookups down.
-   **Wide fan-out p99 tail-latency amplification**:
    -   Flag wide parallel RPC fan-outs where a single straggler shard dictates
        end-to-end p99 latency without hedged or backup requests, partial-result
        fallbacks, or shard pruning.
-   **Over-fetching and redundant serialization**:
    -   Flag high-QPS handlers fetching or serializing bulky unused proto
        subtrees, repeating conversions across internal hops, or omitting field
        masks and projections.

## Verification and Proportionality Check

-   Trace callers from `codebase-map.md` entry points to confirm the code sits
    on a live hot serving or data-pipeline path before raising a finding.
-   Verify third-party and infrastructure wrapper internals (e.g., Abseil
    locking, Streamz RCU or `string_view` lookups, proto `Enum_Name` tables)
    before claiming allocations or mutex contention.
-   Treat historical fleet incident bugs, rollback CLs, or sibling lock-free
    utilities in the same subsystem as supporting evidence alongside source
    verification.
-   State the scaling axis (per-request, per-edge, per-shard, or fleet RAM and
    CPU) and note when a benchmark or profile should verify impact before an
    invasive refactor.
-   Emit `"None"` when hot paths are well-bounded or the target is cold-path
    tooling.
