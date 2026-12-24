# Performance and efficiency lens

Load with Critique Rubric only when `codebase-map.md` shows hot serving or
pipeline paths, fan-out latency sensitivity, memory pressure, or supplied
profiles/benchmarks. Leave isolation, lock ordering, retries, and overload to
[Architecture and Data Lens](architecture-and-data-lens.md). Report verified
cliffs; emit `"None"` when clean or on cold paths.

## Evidence discipline and cold-path silence

-   Skip low-QPS CLIs, admin scripts, config generators, and tooling unless
    evidence shows blocking multi-second stalls or unbounded memory; emit
    `"None"` instead of cold-path micro-optimizations.
-   Keep primary findings inside `{target_dir}` and its boundary contracts.
-   Tag findings `Profile-Verified` (CPU/heap profiles, benchmarks, traces, load
    tests) or `Static Structural Cliff` (hot-path source degrading nonlinearly
    or multiplying expensive work across inner loops). Skip speculative caches
    and constant-factor tweaks without profile proof.

## Hot-path C++ serving and memory cliffs

-   Flag `CopyFrom`, by-value message passing, serialize-then-reparse loops,
    repeated regex/config parsing, or per-request heavy client/channel/`RE2`
    construction inside per-request or per-edge hot loops.
-   Flag high-QPS C++ handlers heap-allocating trees of short-lived messages
    (`new`, `std::make_unique`, stack temporaries merged into arena messages)
    instead of a request-scoped arena allocator.
-   Flag pointer-chasing containers (`std::map`, `std::set`,
    `std::unordered_map`) in hot lookups where `absl::flat_hash_map`/
    `flat_hash_set` or sorted vectors fit when pointer stability is not
    required, and missing `reserve()` when bounds are known.
-   Flag nested `O(N^2)` scans, unbounded full-set table/graph loads, unbounded
    process-local caches/maps without entry/byte caps and eviction, and
    unconditional `LOG`/`VLOG` formatting or `DebugString()` in tight loops.

## Lock contention, blocking callbacks, and fan-out

-   Flag hot paths sharing `absl::Mutex` (`ReaderMutexLock`/`WriterMutexLock`)
    where reloads parse/rebuild configs or models under the exclusive writer
    lock instead of building off-lock and swapping an immutable snapshot.
-   Flag process-wide mutexes, contended atomics, or unsharded caches in hot
    loops over sharded buckets, thread-local counters, or lock-free reads.
-   Flag synchronous disk/network reads, blocking RPCs, heavy compression, or
    batch work inline on RPC, event-loop, or cooperative callback threads.
-   Flag N+1 RPC/DB calls in request loops, wide fan-outs lacking hedged
    requests or shard pruning, and bulky unused message subtrees lacking field
    masks/projections.

## Verification

-   Confirm live hot-path callers from `codebase-map.md`, verify wrapper
    internals (Abseil locks, metrics RCU/`string_view` lookups, `Enum_Name`
    tables) before claiming allocations/contention, and state the scaling axis
    (per-request, per-edge, per-shard, fleet RAM/CPU).
