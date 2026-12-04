<programming>

Optimize for code that is hard to misuse, cheap to change where churn is high,
and boring to trace at 3 AM. Use each cue → move trigger.

## Reversibility and Scope

-   **One-way vs. two-way doors**: Persisted schemas, wires, and shared APIs
    calcify fast; agonize early. Keep leaf glue concrete and easy to delete.
-   **Churn calibration**: Leave ugly, stable, high-blast-radius code alone
    unless touched; refactor where churn or bugs cluster.
-   **Owned callsites**: Update owned callsites directly; reserve default args
    for cross-team migrations.
-   **Reuse and stay surgical**:
    -   Reuse stdlib, core libs, and local helpers (`cs`); prefer ~10 to 20
        inline lines over a cross-team dep for tiny utilities.
    -   Skip stubs, dead flags, and drive-by edits; reshape touched seams over
        bolting on tactical `if`s.

## Boundaries and Abstractions

-   **Single-impl wrapper cue**: 1-impl interface or 1-caller wrapper in owned
    code → stay concrete; earn seams for 2+ impls, I/O/time/RPCs, or volatile
    foreign APIs.
-   **Step-splitting cue**: Sequential unpackers (`Fetcher`/`Parser`/`Writer`) →
    merge around the shared volatile format or policy.
-   **Flag-creep cue**:
    -   Shared helper grows caller flags → skip Strategy trees; inline, prune
        dead branches per caller, and re-extract commonality.
    -   Wait for ~3 callers evolving together before unifying look-alikes.
-   **File-hop and micro-helper cue**:
    -   Over 2 to 3 pass-through files or mixed abstraction levels → collapse
        pass-throughs.
    -   Single-caller helpers hide state mutations → keep linear or
        order-sensitive mutations inline with early returns; split only for real
        abstractions or reuse.

## Data Ownership and Invariants

-   **Duplicate truth and sentinel cue**:
    -   Fields, caches, or booleans can disagree → keep one owner, derive the
        rest, and encode states in enums, `oneof`, or variants.
    -   Absent or unknown values reuse a legal zero or empty value → model
        presence explicitly instead of silent sentinels.
-   **Order-comment cue**: Comments warn to call `Init`/`Validate`/`Close` in
    order → return ready-to-use objects with scope-bound cleanup.
-   **Deep re-checking cue**:
    -   `Validate()` drops proof or internals weaken returns → parse before side
        effects into narrowed types so internals stay total, without
        hyper-typing trivial checks.
    -   One mutable struct fills optionals across steps → use stage types
        (`ParsedX -> PricedX`).

## Failure Modes and Test Signals

-   **Mock-pain cue**:
    -   Branch tests need mock clocks, RPC stubs, or call scripts → split a pure
        core over plain inputs from a thin I/O shell.
    -   Timers, jitter, or async work → inject a simulated clock, seed PRNG (log
        seed on fail), and sync on signals, never `sleep`.
-   **Silent-fallback cue**: Swallowing errors into defaults or forwarding raw
    RPC errors → return contextual errors and own the boundary contract.
-   **Telemetry and 3 AM cue**:
    -   Fallbacks, drops, or async hops → count outcomes with bounded labels
        (zero IDs/PII) and propagate trace context.
    -   Keep hot loops and leaf libraries log-free.
-   **Unbounded-work and perf-cliff cue**:
    -   Cap loops, recursion, queues, caches, batches, and fan-out (backoff,
        jitter, retry budget, idempotency); trace slow-peer and 100x-skew paths.
    -   Avoid day-1 cliffs (N+1 I/O, quadratic scans, in-loop parsing/regex,
        full-set loads); defer caches and micro-opts until profiles prove a
        hotspot.
-   **Bugfix parity cue**: Bug in one branch → check sibling paths for the same
    invariant and add a regression test.

## Execution

-   **Pre-code budget**: Before non-trivial code, state data shape, one-way
    contracts (compare 2 distinct designs with sample callsites when
    irreversible, or `none`), deleted code, abstraction rent, and test seams.
-   **Cold subtractive pass**: Re-read the diff skeptically; delete or inline
    zero-rent indirection without flattening earned seams.

</programming>
