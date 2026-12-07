# Abstraction and API lens

Load alongside Critique Rubric when critiquing libraries, frameworks, or shared
internal APIs. Read public schemas and headers cold before server code, focus on
falsifiable structural probes beyond baseline coding rules in `programming.md`,
and stay silent when clean.

## Ripple, indirection, and unification balance

-   Check how a change ripples across modules by picking one plausible format,
    schema, or policy shift and counting co-changing modules:
    -   Flag wide ripples that expose duplicated internal knowledge leaking
        across boundaries.
-   Trace the call chain needed to reach concrete data or real work:
    -   Flag multi-hop pass-through chains that add indirection without hiding
        complexity or owning a real boundary (exempting pure dispatchers routing
        inputs uniformly to handlers).
    -   Flag sequential routines sliced solely for line count into single-caller
        private helpers that hide shared-state mutations (`void` or
        side-effecting helpers) instead of staying inline.
    -   Flag pass-through variables threaded unchanged down deep call chains and
        shallow decorator stacks mirroring the underlying interface without
        hiding complexity.
-   Check unification balance in both directions:
    -   Flag premature unification where shared helpers grow caller-specific
        flags or speculative strategy hierarchies across divergent callers.
    -   Flag overdue unification where multiple callers duplicate identical,
        non-trivial protocol boilerplate that must evolve together and risks
        subtle bug drift.
-   Inspect deletion seams and coupling between wire and storage schemas:
    -   Flag experiments or V2 migrations scattered across conditional branches
        instead of isolated behind one dispatch seam where V1 deletes cleanly.
    -   Flag wire and storage types shared solely to avoid duplication, binding
        external RPC shapes directly to persisted schemas.

## Boundary and contract red flags

### Policy, coupling, and contract clarity

-   Separate general mechanisms from volatile caller policy:
    -   Flag core APIs growing workflow-specific methods or braiding domain
        policy, time, and execution order inside a generic mechanism where
        fewer, simpler general-purpose primitives would shrink the interface.
    -   Flag stable, objectively specifiable solvers buried inside volatile
        framework callbacks carrying product policy, constructors taking
        per-call work or methods taking lifetime collaborators, and APIs
        mirroring narrow transient requirements or catch-all bags instead of the
        slow-moving core domain noun.
-   Spot chained delegate calls and tightly coupled helper pairs:
    -   Flag chained delegate calls (`a.getB().doThing(...)`) where callers
        reach through an intermediary instead of hiding the delegate on a
        coherent coordinator or removing the middleman.
    -   Flag helper pairs whose contracts cannot be understood without reading
        both implementations side by side.
-   Require concise, unambiguous contracts and names:
    -   Flag classes, methods, or fields whose contract cannot be stated
        concisely in plain language without a long list of caveats or hidden
        caller obligations.
    -   Flag vague or overloaded nouns (`data`, `info`, or one term covering
        distinct concepts) and comments that narrate syntax while omitting
        units, bounds, and invariants.
-   Flag general abstractions cluttered with single-caller special cases that
    belong in the caller.

### Configuration, test seams, and ownership

-   Pull implementation complexity downward instead of pushing choices onto
    callers:
    -   Flag public APIs pushing implementation choices onto callers through
        speculative `Options` fields, tuning knobs, or caller rituals instead of
        sound defaults (exempting caller-owned domain policy and single-site
        kill-switches with retirement conditions).
    -   Flag shared APIs whose semantics are too tangled or coupled to backend
        internals to admit a simple, self-contained in-memory fake.
    -   Flag parsers exposing dialect options or silent coercions, serializer
        knobs emitting non-standard forms, and `_light` reimplementation forks
        signaling shared-API bloat.
    -   Flag test-only public setters and hooks where narrow constructors or
        package-internal test seams belong.
-   Flag APIs relying on implicit temporal or lock coupling: undocumented call
    ordering (`Prepare`, `Validate`, `Commit`), external locks held by the
    caller, or parallel containers kept in sync by hand.
-   Enforce clear ownership, identity, and value boundaries:
    -   Flag ambiguous ownership, thread-safety, or hidden staleness semantics
        on returned pointers, slices, or cached handles.
    -   Flag stateful graph pointers conflating entity identity with ambient
        mutable reachability (forcing `const_cast` workarounds or blocking
        multithreading).
    -   Flag shared mutable objects passed across non-I/O boundaries where
        immutable value snapshots would isolate state, and mutable wrappers with
        getters and setters that expose raw fields without enforcing invariants.

### Wire formats, mutable resources, and ergonomics

-   Keep internal representation out of durable wire contracts:
    -   Flag internal database row IDs or refactorable source and package names
        (`type_url` / `full_name()`) persisted on durable wires, extensions
        embedded directly inside core generated targets instead of separate
        files, and untyped catch-all string bags acting as cross-team control
        flow.
    -   Flag APIs forcing callers to pass internal types, or exposing public
        struct layouts, map order, or raw error strings without explicit non-API
        boundaries.
-   Check mutable resource contracts, pagination, and partial updates:
    -   Flag mutable fields edited by both client and server (missing
        `OUTPUT_ONLY effective_*` or `reconciling`), lifecycle `state` that
        clients can write without transition verbs, multivariate `bool` flag
        soup instead of `*_UNSPECIFIED = 0` enums, and multi-axis enums
        conflating state, actor, or reason.
    -   Flag retry tokens or transport metadata persisted in canonical state
        instead of kept on ephemeral transport events.
    -   Flag unbounded collection `List` APIs missing day-1 finite default
        pagination and opaque tokens, and wholesale proto overwrites missing
        `FieldMask`, delta ops, or repeated messages over scalars.
-   Flag generic positional returns (`pair`, `tuple`, untyped dicts) that
    obscure field roles at callsites, and internal event buses or callback
    registries hiding simple direct calls.

## Misuse resistance and error ergonomics

-   Eliminate half-initialized lifecycles and sentinel overloading:
    -   Flag multi-step init or teardown rules documented only in comments
        instead of ready-to-use constructors and scope-bound cleanup.
    -   Flag absent or unknown values collapsed into legal zero or empty values
        or unsafely overloaded sentinels.
-   Keep error handling layered and control flow free of special-case sprawl:
    -   Flag APIs forcing callers to repeat the same benign edge guard, retry,
        log, or status translation instead of making the call total, masking
        bounded recoverable transients inside the owning layer, or aggregating
        error policy at one boundary while keeping permanent faults loud.
    -   Flag control flow sprouting `if (empty)`, `if (first)`, or `if (last)`
        guards or flag matrices that a cleaner data representation (half-open
        ranges, identity values, closed variants) would eliminate.
    -   Flag asymmetric invariants checked on only one side of a write/encode
        and read/decode boundary.
