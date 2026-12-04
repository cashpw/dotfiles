# Abstraction and API Lens

Load alongside Critique Rubric when critiquing libraries, frameworks, or shared
internal APIs. Focus on falsifiable structural probes beyond baseline coding
rules in `programming.md` and stay silent when clean.

## Ripple, Indirection, and Unification Balance

-   **Change-ripple test**: Pick one plausible format, schema, or policy shift
    and count co-changing modules; wide ripples expose duplicated secret
    knowledge leaking across boundaries.
-   **File-hop and micro-helper test**:
    -   Count files opened to reach concrete data or real work; > 2 to 3
        pass-through hops signal shallow over-abstraction (exempting pure
        dispatchers routing inputs uniformly to handlers).
    -   Flag sequential routines sliced solely for line count into single-caller
        private helpers hiding shared-state mutations (`void` or side-effecting
        helpers) instead of staying inline.
    -   Flag pass-through variables threaded unchanged down deep call chains and
        shallow decorator stacks mirroring the underlying interface without
        hiding complexity.
-   **Premature vs. overdue unification**: Flag both premature unification
    (shared helpers growing caller-specific flags or speculative Strategy
    hierarchies across divergent callers) and overdue unification (3 or more
    callers copying identical protocol boilerplate with subtle bug drift).
-   **Deletion seams and wire-vs-storage coupling**:
    -   Flag experiments or V2 migrations scattered across conditional branches
        instead of isolated behind one dispatch seam where V1 deletes cleanly.
    -   Flag DRY-coupled wire and storage types binding external RPC shapes to
        persisted schemas.

## Boundary and Contract Red Flags

-   **Caller-shaped APIs and braided policy/mechanism**:
    -   Flag core APIs growing workflow-specific methods or braiding domain
        policy, time, and execution order inside a generic mechanism where
        fewer, simpler general-purpose primitives would shrink the interface.
    -   Flag stable, objectively specifiable solvers buried inside volatile
        product-policy framework callbacks, constructors taking per-call work or
        methods taking lifetime collaborators, and APIs mirroring narrow
        transient requirements or catch-all bags instead of the slow-moving core
        domain noun.
-   **Chained access and coupled helper pairs**:
    -   Flag train-wreck chains (`a.getB().doThing(...)`) where callers reach
        through an intermediary instead of hiding the delegate on a coherent
        coordinator or removing the middleman.
    -   Flag helper pairs whose contracts cannot be understood without reading
        both implementations side by side.
-   **Hard-to-describe contracts and overloaded nouns**: Flag classes, methods,
    or fields needing > 1 to 2 plain sentences or a caveat list to specify,
    vague or overloaded nouns (`data`, `info`, one term covering distinct
    concepts), or comments narrating syntax while omitting units, bounds, and
    invariants.
-   **One-off caller branches in shared code**: Flag general abstractions
    cluttered with single-caller special cases that belong in the caller.
-   **Config-knob punting, parser options, and `_light` forks**:
    -   Flag public APIs punting implementation choices onto callers via
        speculative `Options` fields, tuning knobs, or caller rituals instead of
        pulling complexity downwards with sound defaults (exempting caller-owned
        domain policy and single-site kill-switches with retirement conditions).
    -   Flag shared APIs whose semantics resist a 1-to-2-day naive in-memory
        implementation, parsers exposing dialect options or silent coercions,
        serializer knobs emitting non-standard forms, and `_light`
        reimplementation forks signaling shared-API bloat.
    -   Flag test-only public setters and hooks instead of narrow constructors
        or package-internal test seams.
-   **Implicit temporal or lock coupling**: Flag APIs relying on undocumented
    call ordering (`Prepare`, `Validate`, `Commit`), caller-held external locks,
    or parallel containers kept in sync by hand.
-   **Ownership, identity-vs-capability, and value-boundary leaks**:
    -   Flag ambiguous ownership, thread-safety, or hidden staleness semantics
        on returned pointers, slices, or cached handles.
    -   Flag stateful graph pointers conflating entity identity with ambient
        mutable reachability (forcing `const_cast` workarounds or blocking
        multithreading).
    -   Flag shared mutable objects passed across non-I/O boundaries where
        immutable value snapshots would isolate state, and anemic stateful
        getter/setter bags exposing raw fields without enforcing invariants.
-   **Wire symbol leaks, spliced extensions, and string bags**:
    -   Flag internal DB row IDs or refactorable source/package names
        (`type_url` / `full_name()`) persisted on durable wires, extensions
        spliced inside core generated targets instead of separate files, and
        untyped catch-all string bags acting as cross-team control flow.
    -   Flag APIs forcing callers to pass internal types, or exposing public
        struct layouts, map order, or raw error strings without explicit non-API
        boundaries.
-   **Mutable resource contracts, transport drift, pagination, and updates**:
    -   Flag mutable fields edited by both client and server (missing
        `OUTPUT_ONLY effective_*` or `reconciling`), client-writable lifecycle
        `state` lacking transition verbs, multivariate `bool` flag soup instead
        of `*_UNSPECIFIED = 0` enums, and multi-axis enums conflating state,
        actor, or reason.
    -   Flag zero-semantic-drift retries or transport tokens persisted in
        canonical state instead of ephemeral transport events.
    -   Flag unbounded collection `List` APIs missing day-1 finite default
        pagination and opaque tokens, and wholesale proto overwrites missing
        `FieldMask`, delta ops, or repeated messages over scalars.
-   **Positional containers and gratuitous indirection**: Flag generic
    positional returns (`pair`, `tuple`, untyped dicts) that obscure field roles
    at callsites, and internal event buses or callback registries hiding simple
    direct calls.

## Misuse Resistance and Error Ergonomics

-   **Half-initialized lifecycles and zero-as-absent**:
    -   Flag multi-step init or teardown rules documented only in comments
        instead of ready-to-use constructors and scope-bound cleanup.
    -   Flag absent or unknown values collapsed into legal zero or empty values
        or unsafely overloaded sentinels.
-   **Error layering and special-case branch sprawl**:
    -   Flag APIs forcing callers to repeat the same benign edge guard, retry,
        log, or status translation instead of making the call total, masking
        bounded recoverable transients inside the owning layer, or aggregating
        error policy at one boundary while keeping permanent faults loud.
    -   Flag control flow sprouting `if (empty)`, `if (first)`, or `if (last)`
        guards or flag matrices that a cleaner data representation (half-open
        ranges, identity values, closed variants) would eliminate.
    -   Flag asymmetric invariants checked on only one side of a write/encode
        and read/decode boundary.
