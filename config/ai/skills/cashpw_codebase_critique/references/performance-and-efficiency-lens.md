# Performance and efficiency lens

Load alongside Critique Rubric only when `codebase-map.md` shows hot serving or
data-pipeline paths, fan-out latency sensitivity, memory-pressure risk, or
user-supplied profiles or benchmarks. Leave storage isolation, blocking I/O or
RPCs under locks, lock-ordering correctness, retry budgets, bulkheads, and
unbounded queue or fan-out availability collapse to the Data and Distributed
Systems Lens. Report concrete hot-path cliffs grounded in source or profiles,
and emit `"None"` when clean or on cold paths.

## Evidence discipline and cold-path silence

-   Skip low-QPS CLIs, one-shot admin scripts, config generators, and developer
    or agent tooling unless `codebase-map.md` or user evidence shows real
    latency drag (such as multi-second startup or loop stalls blocking humans or
    agents) or unbounded memory growth:
    -   Emit `"None"` instead of flagging cold-path micro-optimizations.
-   Keep primary findings inside `{target_dir}` and its boundary contracts:
    -   Omit flaws in direct callers outside the package or place them in Agent
        Details.
-   Tag every finding as either `Profile-Verified` or `Static Structural Cliff`:
    -   Use `Profile-Verified` when backed by supplied CPU or heap profiles,
        benchmarks, distributed traces, or load-test numbers.
    -   Use `Static Structural Cliff` for an algorithmic, allocation,
        lock-stall, or fan-out pattern verified in hot-path source that degrades
        nonlinearly under real traffic or multiplies expensive per-item work
        (such as heap message allocation, full copies, or RPCs) across an inner
        per-edge or per-element hot loop.
-   Skip minor constant-factor tweaks, speculative caches, or micro-level code
    motion unless profile data proves they dominate serving CPU or latency.

## Hot-path C++ serving and memory cliffs

### Proto, allocation, and container cliffs

-   Flag message deep-copies, re-parsing, and heavy client construction in hot
    loops:
    -   Flag full protobuf copies (`CopyFrom`, by-value message passing), round
        trips that serialize and immediately parse data again, or repeated
        regex, textproto, or config parsing inside per-request or per-edge hot
        loops instead of const references, views, or pre-parsed immutable
        snapshots.
    -   Flag per-request construction of heavy reusable objects (such as RPC or
        database clients, network channels, or compiled `RE2` instances) inside
        serving handlers instead of sharing initialized instances across
        requests.
-   Flag high-QPS C++ handlers allocating large trees of short-lived messages
    directly on the heap (`new`, `std::make_unique`, or stack temporaries merged
    into arena messages) instead of a request-scoped arena allocator, which
    causes allocator contention and silent cross-arena deep copies.
-   Flag container churn and missing `reserve()` calls:
    -   Flag pointer-chasing containers (`std::map`, `std::set`,
        `std::unordered_map`) in hot lookup loops where `absl::flat_hash_map`,
        `absl::flat_hash_set`, or sorted contiguous vectors fit without
        pointer-stability needs.
    -   Flag hot-loop `std::vector` or hash-table construction omitting
        `reserve()` when size bounds are known, causing repeated reallocations
        and rehashes.

### Scans, caches, and hot-loop logging

-   Flag quadratic scans and unbounded full-set loads:
    -   Flag nested `O(N^2)` loops over growing collections (such as graph
        edges, steps, or candidate sets) that turn traffic or input growth into
        CPU spikes.
    -   Flag serving handlers loading entire tables, graphs, or result sets into
        memory without pagination or tight bounds.
-   Flag unbounded process-local caches, memo tables, or per-key maps lacking
    strict entry or byte limits and eviction policies (especially when keyed by
    request inputs), risking gradual memory leaks or sudden OOM kills under
    skewed traffic.
-   Flag unconditional `LOG` or `VLOG` formatting, `DebugString()` on large
    messages, or eager string assembly inside tight serving loops that burn CPU
    even when logs are filtered out.

## Lock contention and tail-latency stalls

-   Flag hot serving paths sharing an `absl::Mutex` (`ReaderMutexLock` and
    `WriterMutexLock`) where periodic reloads parse or rebuild configs, maps, or
    models while holding the exclusive writer lock, stalling p99 tail latency
    across all reader threads instead of building off-lock and swapping an
    immutable snapshot.
-   Flag single process-wide mutexes, contended atomics, or unsharded shared
    caches touched per request or inner-loop step instead of sharded buckets,
    thread-local counters, or lock-free immutable reads.
-   Flag synchronous disk or network file reads, blocking RPCs, heavy
    compression, or batch post-processing running inline on RPC, event-loop, or
    cooperative-scheduler callback threads, where blocking work starves sibling
    tasks and inflates p99 tail latency.

## RPC fan-out latency and fleet cost drivers

-   Flag N+1 per-item RPC or database calls inside request loops that multiply
    round-trip latency and backend QPS instead of batching, prefetching, or
    pushing lookups down.
-   Flag wide parallel RPC fan-outs where a single straggler shard dictates
    end-to-end p99 latency without hedged or backup requests, partial-result
    fallbacks, or shard pruning.
-   Flag high-QPS handlers fetching or serializing bulky unused message
    subtrees, repeating conversions across internal hops, or omitting field
    masks and projections.

## Verification and proportionality check

-   Trace callers from `codebase-map.md` entry points to confirm the code sits
    on a live hot serving or data-pipeline path before raising a finding,
    treating historical incident bugs, revert commits, or sibling lock-free
    utilities in the same subsystem as supporting evidence alongside source
    checks.
-   Verify third-party and infrastructure wrapper internals (for example: Abseil
    locking, metrics-library RCU or `string_view` lookups, and generated
    `Enum_Name` tables) before claiming allocations or mutex contention.
-   State the scaling axis (per-request, per-edge, per-shard, or fleet RAM and
    CPU) and note when a benchmark or profile should verify impact before an
    invasive refactor.
-   Emit `"None"` when hot paths are well-bounded or the target is cold-path
    tooling.
