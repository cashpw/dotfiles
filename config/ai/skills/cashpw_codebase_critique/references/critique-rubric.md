# Codebase Critique Rubric

Apply this rubric alongside `programming.md` (`rules/programming.md` is already
always-on when configured; read `~/.config/ai/prompts/programming.md` if
absent) when running as a `Critic` or synthesizing `codebase-critique.md`.
Focus on high-impact structural flaws and stay silent on clean areas.

## 1. Proportionality, Greenfield Contrast, and Chesterton's Fence

-   **Calibrate to verified stakes**: Gauge domain difficulty and stakes from
    evidence (callers, serving scale or SLO, irreversibility of safety,
    security, or silent-corruption faults, and recovery cost), and size findings
    and fixes across all lenses to match.
    -   On mixed-stakes code, concentrate rigor at irreversible or trust seams
        (credentials, destructive writes) and keep low-stakes glue simple.
-   **Sketch a stakes-sized greenfield baseline**: Outline in 3 to 5 bullets
    what the simplest direct design for `{intended_purpose}` needs at those
    stakes (boundaries, state ownership, failure model). On hard-to-reverse
    schemas or shared APIs, sketch 2 distinct alternatives so fixes do not
    anchor on a tweaked status quo.
-   **Verify why a seam exists (Chesterton's Fence)**: Inspect Piper history
    (`critique readonly search` or `g4 filelog`), global callers, `OWNERS`, and
    `TODO(b/...)` markers to check whether an awkward boundary guards an
    external contract, active migration, or past incident.
-   **Test whole-system proportionality**: Individually defensible guards still
    create overbuilt systems when cross-layer glue, handoff schemas, and
    ceremonies dominate the complexity budget; ask which whole layer, language
    hop, or indirection collapses when sized to the real stakes.
-   **Classify each complexity site**:
    -   **Well-Placed Essential**: Earned by domain difficulty or high stakes in
        a deep core or tight irreversible seam; keep intact (zero findings).
    -   **Earned but Awkward**: Protects a justified constraint but leaks or
        amplifies change; preserve the constraint in fixes or `Quarantine`.
    -   **Disproportionate to Stakes**: Handles a real local edge case, yet the
        layer or ceremony exceeds stakes; collapse and note the trade-off.
    -   **Proven Accidental**: Historical drift, dead migration, or speculative
        layer with no active anchor; delete or inline.

## 2. State Ownership, Depth, and Complexity

-   **Verify single owner and lifecycle**: For each core domain entity, check
    whether one module owns authoritative truth and lifecycle (create,
    transition, expire) or whether state is smeared across caches, flags, and
    caller heuristics.
-   **Diagnose operational complexity**: Focus on flaws causing change
    amplification (one policy edit hits many files), cognitive load (callers
    track hidden internals), or unknown unknowns (unclear coupling until
    breakage).
-   **Shrink state space instead of masking chaos**: Flag loose types,
    correlated booleans (`is_x`, `skip_y`), and overloaded sentinels (`""`,
    `-1`, `None`) that force sprawling tests instead of narrowing legal states.

## 3. Trust Boundaries, Churn, Reversibility, and Liveness

-   **Validate once at trust boundaries**: Flag untrusted inputs left raw and
    re-checked inconsistently across internal layers instead of parsed into
    narrowed types at ingress.
-   **Catch silent fallbacks**: Flag paths that swallow errors, drop context, or
    return poison defaults that hide upstream breakage.
-   **Weight by churn velocity, trajectory, and caller footprint**: Check global
    `cs` callers, `BUILD` reverse deps, and recent CL churn (`g4 filelog`). Rank
    active high-churn drag and newly calcifying one-way doors (young schemas or
    APIs gaining callers fast) above stable, low-churn ugly code (route those to
    `Quarantine`).
-   **Treat heavily used behavior as a contract**: Flaws in high-fan-in APIs and
    persisted schemas outrank leaf utilities because callers come to depend on
    every observable quirk.
-   **Check liveness and closed debt**: Inspect Borg or Boq wiring, experiment
    flags, and `TODO(b/...)` bug statuses to separate live risk from dead code
    or finished migrations, routing non-trivial dead-code, stale-flag, or
    migration deletion sweeps to `cashpw-codebase-cleanup` instead of issuing
    deletion advice directly.
-   **Check operability and human-error safety**: On operational tools, admin
    paths, or stateful mutations, check for safe defaults, dry-run previews, and
    guardrails that make operator mistakes hard and recovery safe.

## 4. Test Reality vs. Test Theater

Focus here on architectural symptoms exposed by tests; run
`cashpw-codebase-tests` for full-suite coverage, flake, CI tag, and inner-loop
speed audits.

-   **Trace mock sprawl back to tangled I/O**: Heavy mock setup needed to reach
    core branches signals production logic braided with clocks, storage, or RPCs
    instead of a pure core behind a thin, branch-free I/O shell.
-   **Flag non-deterministic production boundaries**: Production code reaching
    directly for wall clocks, ambient singletons, `sleep` waits, or unseeded
    randomness instead of injected seams prevents deterministic verification and
    hides side effects.

## 5. Second-Order Causality and Silence-First Bar

-   **Connect symptoms to upstream causes**: Trace downstream faults, races,
    change amplification, and brittle tests back to the upstream assumption,
    abstraction, data model, flow, or contract flaw creating them.
-   **Verify contested claims in source**: Confirm disputed invariants and 1-hop
    caller behavior directly in code rather than trusting maps or comments.
-   **Stay silent when clean**: Report zero findings for clean lenses or
    well-placed essential complexity, and skip style nits instead of padding.
