<programming>

Optimize for code that is hard to misuse, cheap to change where churn is high,
and boring to trace at 3 AM.

## Scope and boundaries

-   Design persisted schemas, wire formats, and shared APIs carefully.
-   Keep leaf glue concrete and easy to delete.
-   Leave stable, ugly code with a large blast radius alone unless touching it.
-   Update owned callsites directly, reserving default arguments for cross-team
    migrations.
-   Reuse local or standard helpers via code search, preferring a short inline
    helper over a cross-team dependency.
-   Skip stubs, dead flags, and drive-by edits.
-   Reshape the touched seam instead of bolting on tactical branches.
-   Keep single-implementation interfaces and single-caller wrappers concrete in
    owned code, abstracting only for 2+ implementations, I/O, time, RPCs, or
    volatile APIs.
-   Merge sequential stages (`Fetcher`, `Parser`, `Writer`) around their shared
    volatile format or policy.
-   Inline shared helpers that grow caller flags instead of adding strategy
    classes, then re-extract shared logic.
-   Wait to unify look-alike code until callers evolve together for the same
    reason.
-   Keep control flow shallow:
    -   Collapse pass-through files and mixed abstraction levels.
    -   Keep linear or order-sensitive state mutations inline with early
        returns.
    -   Extract a singular item helper from a plural loop only when per-item
        validation and state transforms blur the loop.

## Data ownership and invariants

-   Keep one owner per state and derive secondary values.
-   Model mutually exclusive states with enums, `oneof`, or variants instead of
    competing booleans or caches.
-   Model absent or unknown values explicitly instead of overloading zero or
    empty sentinels.
-   Return ready-to-use scoped objects instead of requiring callers to call
    `Init`, `Validate`, and `Close` in order.
-   Parse inputs into narrowed or stage types (`ParsedOrder`, then
    `PricedOrder`) before side effects so internals stay total.

## Tests, telemetry, and bounds

-   Split a pure core from a thin I/O shell when branch tests need fake clocks,
    RPC stubs, or scripted calls.
-   Inject a simulated clock, seed the PRNG (logging the seed on failure), and
    synchronize on signals instead of calling `sleep`.
-   Inspect sibling paths for the same invariant and add a regression test on
    every bug fix.
-   Return contextual errors instead of swallowing failures into defaults or
    forwarding raw RPC errors.
-   Observe boundaries without flooding hot paths:
    -   Count fallbacks, drops, and async hops with bounded labels (zero IDs or
        PII).
    -   Keep hot loops and leaf libraries free of logging.
-   Cap retries, queues, caches, batches, and fan-out with backoff, jitter,
    retry budgets, and idempotency.

## Comments and execution

-   Comment only non-obvious invariants, workarounds, or domain terms.
-   Put change rationale and rejected alternatives in commit or PR descriptions.
-   Before non-trivial code, state a brief plan covering reusable helpers,
    irreversible contracts, and test seams.

</programming>
