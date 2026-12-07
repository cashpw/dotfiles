# Codebase critique rubric

Apply this rubric alongside `programming.md` (`rules/programming.md` is already
always-on when configured; read `~/.config/ai/prompts/programming.md` if absent)
when running as a `Critic` or synthesizing `codebase-critique.md`. Focus on
high-impact structural flaws and stay silent on clean areas.

## 1. Proportionality, greenfield contrast, and existing constraints

### Stakes and greenfield baseline

-   Calibrate findings and fixes across all lenses to verified stakes: gauge
    domain difficulty from callers, serving scale or SLO, irreversibility of
    safety, security, or silent-corruption faults, and recovery cost:
    -   Concentrate rigor at irreversible or trust seams (credentials,
        destructive writes) on code with mixed stakes while keeping low-stakes
        glue simple.
-   Briefly outline a greenfield baseline sized to the stakes for
    `{intended_purpose}` covering boundaries, state ownership, and failure
    model:
    -   Sketch 2 distinct alternatives on hard-to-reverse schemas or shared APIs
        so fixes do not anchor on a tweaked status quo.
-   Verify why an awkward boundary exists before proposing removal (Chesterton's
    Fence) by inspecting VCS history (`jj log` or `git log`), repo-wide callers
    (`rg`), module owners, and `TODO` issue markers for an external contract,
    active migration, or past incident.
-   Test whole-system proportionality when cross-layer glue, handoff schemas,
    and ceremonies dominate the complexity budget, asking which whole layer,
    language hop, or indirection collapses when sized to real stakes.

### Complexity classification

Classify each complexity site into one of four buckets:

-   `Well-Placed Essential`: earned by domain difficulty or high stakes in a
    deep core or tight irreversible seam. Keep intact with zero findings.
-   `Earned but Awkward`: protects a justified constraint yet leaks or amplifies
    change. Preserve the constraint in fixes or route to `Quarantine`.
-   `Disproportionate to Stakes`: handles a real local edge case while adding a
    layer or ceremony that exceeds stakes. Collapse and note the trade-off.
-   `Proven Accidental`: historical drift, dead migration, or speculative layer
    with no active anchor. Delete or inline.

## 2. State ownership, depth, and complexity

-   Verify single ownership and lifecycle for each core domain entity, checking
    whether one module owns authoritative truth (create, transition, expire) or
    whether state is smeared across caches, flags, and caller heuristics.
-   Diagnose operational complexity that causes change amplification (one policy
    edit touches unrelated files across multiple modules), cognitive load
    (callers track hidden internals), or unknown unknowns (unclear coupling
    until breakage).
-   Shrink legal state space instead of masking chaos: flag loose types,
    correlated booleans (`is_x`, `skip_y`), and overloaded sentinels (`""`,
    `-1`, `None`) that force sprawling tests.

## 3. Trust boundaries, churn, reversibility, and liveness

### Boundaries and fallbacks

-   Validate untrusted inputs once at trust boundaries, flagging inputs left raw
    and re-checked inconsistently across internal layers instead of parsed into
    narrowed types at ingress.
-   Flag silent fallbacks that swallow errors, drop context, or return
    misleading placeholder defaults that mask upstream breakage.
-   Check operability and human-error safety on operational tools, admin paths,
    and stateful mutations, verifying safe defaults, dry-run previews, and
    recovery guardrails.

### Churn, contracts, and liveness

-   Weight findings by churn velocity, trajectory, and caller footprint using
    repo-wide search (`rg`), build reverse dependencies, and recent commit churn
    (`jj log` or `git log`):
    -   Rank active high-churn drag and newly calcifying one-way doors (young
        schemas or APIs gaining callers fast) above stable, low-churn ugly code
        (route those to `Quarantine`).
-   Treat heavily used behavior as a contract because flaws in APIs with high
    fan-in and persisted schemas outrank leaf utilities once callers depend on
    every observable quirk.
-   Inspect deployment configs, feature flags, and `TODO` issue statuses to
    separate live risk from dead code or finished migrations, routing
    non-trivial dead-code, stale-flag, or migration deletion sweeps to
    `cashpw-codebase-cleanup` instead of issuing deletion advice directly.

## 4. Test reality vs. brittle implementation tests

Focus here on architectural symptoms exposed by tests; run
`cashpw-codebase-tests` for full-suite coverage, flake, CI tag, and inner-loop
speed audits.

-   Trace heavy mock setup back to production logic braided with clocks,
    storage, or RPCs instead of a pure core behind a thin, branch-free I/O
    shell.
-   Flag production boundaries reaching directly for wall clocks, ambient
    singletons, `sleep` waits, or unseeded randomness instead of injected seams,
    which prevents deterministic verification and hides side effects.

## 5. Second-order causality and bar for defaulting to silence

-   Trace downstream faults, races, change amplification, and brittle tests back
    to the upstream assumption, abstraction, data model, flow, or contract flaw
    creating them.
-   Verify contested invariants and 1-hop caller behavior directly in source
    code rather than trusting maps or comments.
-   Report zero findings for clean lenses or well-placed essential complexity,
    skipping style nits instead of padding.
