<programming>

Optimize for code that is hard to misuse, cheap to change where churn is high,
and boring to trace at 3 AM.

## Reversibility and scope

-   Design persisted schemas, wire formats, and shared APIs carefully up front
    because they calcify fast, and keep leaf glue concrete and easy to delete.
-   Leave stable, ugly code with a large blast radius alone unless you already
    touch it, focusing refactoring where churn or bugs cluster.
-   Update owned callsites directly, and reserve default arguments for
    cross-team migrations.
-   Reuse existing libraries and keep edits surgical:
    -   Reuse standard, core, and local helpers found via code search,
        preferring a short inline helper over a cross-team dependency for small
        utilities.
    -   Skip stubs, dead flags, and drive-by edits, reshaping the seam you touch
        instead of bolting on tactical `if` branches.

## Boundaries and abstractions

-   Keep single-implementation interfaces and single-caller wrappers concrete in
    owned code, adding an abstraction only for 2+ implementations, I/O, time,
    RPCs, or volatile external APIs.
-   Merge sequential stages (`Fetcher`, `Parser`, `Writer`) around the volatile
    format or policy they share.
-   Keep shared helpers focused and wait to unify look-alike code:
    -   Inline a shared helper when it grows caller flags instead of adding
        strategy classes, prune dead branches per caller, and re-extract only
        shared logic.
    -   Wait until multiple callers evolve together for the same reason before
        unifying look-alike code.
-   Keep control flow local and shallow:
    -   Collapse pass-through files or mixed abstraction levels that force
        hopping across files to trace one action.
    -   Keep linear or order-sensitive state mutations inline with early
        returns, splitting helpers only for real abstractions or reuse.
    -   When a loop over a collection grows hard to trace, keep the loop in a
        plural function and move the work for one item into a focused singular
        helper (for example: `addKeeperIndices(items)` owns the loop and calls
        `addKeeperIndex(item)` when each iteration validates and transforms
        state); keep trivial wrappers inline.

## Data ownership and invariants

-   Keep one owner per state, derive secondary values, and model mutually
    exclusive states with enums, `oneof`, or variants instead of booleans or
    caches that can disagree.
-   Model absent or unknown values explicitly instead of overloading a legal
    zero or empty value as a sentinel.
-   Return ready-to-use objects with cleanup tied to scope instead of comments
    warning callers to call `Init`, `Validate`, and `Close` in order.
-   Narrow types early so internal functions stay total:
    -   Parse inputs into narrowed types before side effects so internals stay
        total instead of dropping proof in `Validate()`, without over-typing
        trivial checks.
    -   Replace a mutable struct that fills optional fields across steps with
        distinct stage types (for example: `ParsedOrder` then `PricedOrder`).

## Failure modes and testability

Tests and determinism:

-   Split a pure core over plain inputs from a thin I/O shell when branch tests
    need mock clocks, RPC stubs, or scripted call sequences.
-   Inject a simulated clock, seed the PRNG (logging the seed on failure), and
    synchronize on signals instead of calling `sleep` for timers, jitter, or
    async work.
-   Inspect sibling paths for the same invariant and add a regression test when
    fixing a bug in one branch.

Errors, telemetry, and bounds:

-   Return contextual errors and own the boundary contract instead of swallowing
    errors into defaults or forwarding raw RPC errors.
-   Observe boundaries without flooding hot paths:
    -   Count fallbacks, drops, and async hops with bounded labels (zero IDs or
        PII) and propagate trace context.
    -   Keep hot loops and leaf libraries free of logging.
-   Cap loops, recursion, queues, caches, batches, and fan-out using backoff,
    jitter, retry budgets, and idempotency, and trace slow peers and heavily
    skewed inputs.
-   Prevent obvious performance cliffs (N+1 I/O, quadratic scans, parsing or
    compiling regexes inside a loop, and loading the entire set), deferring
    caches and micro-optimizations until profiles prove a hotspot.

## Comments

-   Prefer expressive types, enums, and names over explanatory comments.
-   Comment briefly on non-obvious invariants, workarounds, or domain vocabulary
    for a reader familiar with the repo outside the subsystem.
-   Put change rationale and rejected alternatives in commit or PR descriptions
    rather than comments that narrate the diff.

## Execution

-   State your plan briefly before writing non-trivial code:
    -   Existing helpers and types you can reuse or consolidate before adding
        new ones.
    -   Data shape and ownership.
    -   Irreversible contracts (compare two designs with sample callsites, or
        state none).
    -   Code you can delete and why each new abstraction pays for itself.
    -   Test seams.
-   Re-read the diff skeptically before finishing, deleting or inlining needless
    indirection while keeping real boundaries intact.

</programming>
