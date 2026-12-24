# Codebase critique rubric

Apply with `programming.md` (`rules/programming.md` is always-on; read
`~/.config/ai/prompts/programming.md` if absent) in `critique` mode. Focus on
upstream structural flaws; stay silent on clean areas.

## 1. Proportionality, greenfield baseline, and Chesterton's Fence

-   Calibrate rigor to verified stakes (callers, serving scale/SLO,
    irreversibility, recovery cost), focusing on irreversible/trust seams while
    keeping low-stakes glue simple.
-   Outline a brief greenfield baseline sized to stakes (boundaries, ownership,
    failure model); sketch 2 options on hard-to-reverse schemas or shared APIs.
-   Check Chesterton's Fence before proposing removal: check VCS history
    (`jj log`/`git log`), repo-wide callers (`rg`), owners, and `TODO`s for
    contracts, migrations, or incidents.
-   Test whole-system proportionality when cross-layer glue, handoff schemas,
    and ceremonies dominate the complexity budget, asking which whole layer,
    language hop, or indirection collapses when sized to real stakes.
-   Classify each complexity site:
    -   `Well-Placed Essential`: earned by domain difficulty/stakes. Keep with
        zero findings.
    -   `Earned but Awkward`: guards a real constraint yet amplifies change.
        Preserve constraint or `Quarantine`.
    -   `Disproportionate to Stakes`: ceremony/layers exceeding stakes. Collapse
        and state trade-off.
    -   `Proven Accidental`: drift, dead migration, or speculative layer. Delete
        or inline.

## 2. State, boundaries, churn, and test seams

-   Verify single ownership and lifecycle per core domain entity rather than
    state smeared across caches, flags, and caller heuristics.
-   Diagnose complexity symptoms: change amplification (one edit ripples across
    unrelated files), cognitive load (callers track hidden internals), and
    unknown unknowns (unclear coupling until breakage).
-   Shrink legal state space by flagging loose types, correlated booleans
    (`is_x`, `skip_y`), and overloaded sentinels (`""`, `-1`, `None`).
-   Validate untrusted inputs once into narrowed types at ingress instead of
    re-checking raw inputs inconsistently across inner layers.
-   Flag silent fallbacks that swallow errors, drop context, or return
    misleading placeholder defaults.
-   Verify safe defaults, dry-run previews, and recovery guardrails on
    operational tools and stateful mutations.
-   Weight findings by churn and caller footprint (`rg`, reverse deps, VCS log):
    rank active high-churn drag and newly calcifying APIs over stable ugly code
    (`Quarantine`).
-   Treat heavily used behavior as a contract (Hyrum's Law): flaws in high
    fan-in APIs and persisted schemas outrank leaf utilities once callers depend
    on observable quirks.
-   Route dead-code, stale-flag, and finished-migration sweeps to
    `cashpw-codebase-cleanup` instead of issuing deletion advice directly.
-   Trace heavy mocks to prod code braided with clocks, storage, RPCs, `sleep`,
    or unseeded RNG (leave full suite, CI, and flake audits to `tests` mode).

## 3. Causality and silence

-   Trace downstream faults and brittle tests to their upstream assumption,
    abstraction, data model, flow, or contract, verified directly in source.
-   Emit zero findings on clean lenses or well-placed essential complexity; skip
    style nits.
