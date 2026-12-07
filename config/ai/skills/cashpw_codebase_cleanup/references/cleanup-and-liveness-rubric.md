# Cleanup and liveness rubric

Apply this rubric when auditing a codebase directory for safe deletion and
unwind work. Prioritize verified, high-leverage dead weight that slows builds,
bloats reviews, or misleads agents, and stay silent on clean areas or actively
maintained code.

## 1. Dead code, targets, build hygiene, and testdata

### Dead targets, symbols, and testdata

-   Flag unreferenced binaries and libraries with zero inbound dependencies in
    `{target_dir}`, zero callers in repo build manifests, and zero production
    wiring across deployment, service, or CI configs.
-   Flag unreferenced functions, classes, single-implementation wrappers, and
    copy-pasted helpers that have zero callers or duplicate a canonical helper
    already used by sibling code, verifying callers repo-wide rather than only
    inside `{target_dir}`.
-   Flag production libraries or symbols whose only remaining reverse
    dependencies or callers are test targets, after confirming zero non-test
    callers across the repo.
-   Flag orphaned golden files, replay traces, and fixture files not referenced
    by any build data list, glob pattern, or test path string, checking both
    exact filenames and parent directory references before flagging.

### Build hygiene and visibility

-   Flag build re-exports that expose unused or legacy targets because
    transitive re-exports hide true callers and block later target removal.
-   Flag unused build dependencies alongside stale `#include` lines or imports
    (including stale `// IWYU pragma: keep` comments carried over from copied
    files, verified via VCS history) while respecting intentional comments that
    document non-header or link-only dependencies:
    -   Warn about link-only risk when removing dependencies: header-based
        checks miss a library that only defines a symbol declared in another
        header, so removing it can pass local unit tests yet break downstream
        binaries at link time. Recommend building the enclosing
        reverse-dependency closure when executing removals.
-   Flag overbroad public exports or package visibility whose actual callers sit
    inside one module or subsystem, and note mismatched visibility grants (for
    example: an online-only library exposed to offline packages):
    -   Tightening visibility keeps external or incompatible callers from
        calcifying against internal seams.

## 2. Stale flags, unfinished migrations, and closed TODO debt

Treat flags and dual-path migrations conservatively because live traffic and
rollout skew make single-commit deletion dangerous.

### Flag ramp, holdback, and lifecycle checks

-   Confirm 100% rollout and owner intent before recommending unwind, separating
    fully launched flags from permanent holdbacks:
    -   High-QPS serving stacks often keep a permanent 1% or cumulative holdback
        arm for long-term quality tracking.
-   Verify downstream or chained feature flags end-to-end rather than trusting a
    child flag's local allocation:
    -   A downstream flag set to 100% still serves 0% effective traffic if its
        upstream trigger or parent group is not fully ramped.
-   Preserve emergency killswitches and operational capacity-shedding flags kept
    at default for incident response unless owners confirm retirement.
-   Respect mobile and desktop client lifecycles where older app releases stay
    live in the field for weeks or months:
    -   Avoid changing default values or deleting conditional overrides on
        client flags while older app versions remain active.

### Overrides, managed configs, and closed debt

-   Check both code defaults and live runtime or deployment config overrides
    before picking the constant to inline for a flag.
-   Route generated or checksum-protected feature-flag configs through their
    owning flag-management CLI instead of hand-editing generated files.
-   Flag unfinished V1/V2 migrations: dual implementations, compatibility
    adapters, or `use_v2_*` branches whose tracking issue is closed or stalled
    and whose legacy arm carries zero traffic.
-   Check referenced `TODO` issue IDs to find resolved, obsolete, or duplicate
    issues still guarding shims or workarounds, reading each resolution first so
    you skip workarounds closed as won't-fix or superseded by another tracking
    issue.

### Multi-commit unwind ordering

Deleting a flag definition while running or rollback binaries still read or link
it breaks live services and trips config-push safety checks.

Order every `Flag / Migration Unwind` candidate across four stages:

1.  Finalize the launch or remove overrides (Commit 1): finalize a 100% launch
    (or delete a 0% experiment or deployment override) so config matches the
    steady-state value.
2.  Bake and verify rollout: confirm Commit 1 reached every serving environment
    before removing branches.
3.  Deprecate the flag and delete the branch (Commit 2):
    -   For managed feature flags, mark the flag deprecated, inline the
        steady-state constant in code and templates, prune flag includes, and
        simplify tests.
    -   For binary or CLI flags, remove flag reads and dead branches, deleting
        the flag definition only after runtime config overrides are gone and
        rolled out.
4.  Delete newly unreferenced code and flag definitions (Commit 3): remove
    libraries and targets left unreferenced after Commit 2, and clean up
    deprecated flag definitions once serving binaries roll past Commit 2.

## 3. False-positive safety checks

Verify every applicable guard below before placing any item in
`Safe 1-Commit Delete`. Route any candidate to
`Needs Caller Check / Owner Sign-off` if a guard applies or lacks concrete tool
proof.

### Wire, registration, and reflection guards

-   Never place schema fields or enum values sent over the wire or persisted in
    `Safe 1-Commit Delete` without proof that no live RPC peer, rollback binary,
    long-lived client, batch or analytics pipeline, or replay and historical
    database record still decodes that tag:
    -   Recommend `deprecated = true` first, followed by
        `reserved <tag>, "<name>"` after rollout and data retention windows
        clear, so field numbers are never accidentally reused.
-   Verify registry keys and callers repo-wide before calling any link-time
    registered target dead (`alwayslink = 1`, `REGISTER_*` macros, factory
    registries, or global static initializers that run at startup with zero
    direct symbol calls).
-   Run literal string searches repo-wide for reflection and dynamic string
    lookup (`DescriptorPool`, `FindFieldByName`, `Any` type URLs, string-keyed
    factories, RPC service names, and dynamic config loading) that hide callers
    from symbol search.
-   Check runtime data files, asset bundles, and glob consumers for binaries,
    scripts, templates, and fixtures loaded at runtime without appearing in code
    imports.

### Bindings, external entry points, telemetry, and open branches

-   Inspect cross-language binding files and symbol substrings (`.swig`,
    `JNIEXPORT`, `extern "C"`, Cgo, or pybind wrappers) before marking native
    APIs dead.
-   Verify out-of-repo runtime entry points (`systemd` user timers or services,
    cron, agent hooks, dotfiles, or external automation) or route those tools
    and scripts to `Needs Caller Check / Owner Sign-off`.
-   Route telemetry counters with no repo references to
    `Needs Caller Check / Owner Sign-off` because runtime counters can feed live
    dashboards, alerts, or ad-hoc queries outside the repository until verified
    or signed off by owners.
-   Check open PRs and active branches touching `{target_dir}` or naming the
    symbol before flagging zero-caller code on the main branch, because it may
    be freshly landed scaffolding for work in flight.

## 4. Risk buckets, dependency order, and evidence contract

Risk bucket                           | Qualification bar                                                                                                                | Required output details
:------------------------------------ | :------------------------------------------------------------------------------------------------------------------------------- | :----------------------
`Safe 1-Commit Delete`                | Zero repo callers, zero false-positive triggers, and zero open PR collisions.                                                    | Exact link, search and build proof, and reverse-dep build check.
`Flag / Migration Unwind`             | Live or ramped flag, runtime override, or dual-path migration needing sequenced removal.                                         | Explicit Commit 1, bake, Commit 2, Commit 3 steps, steady-state value, and config proof.
`Needs Caller Check / Owner Sign-off` | Blocked by wire or storage skew, client lifecycles, holdbacks, killswitches, dynamic hooks, cross-team owners, or missing proof. | Unresolved guard, owner to confirm, and exact check to unblock.

-   Order deletions leaf-first: list dead callers, branches, and overrides
    before the libraries, targets, or flag definitions they depend on so working
    down the hit list never creates broken intermediate states.
-   Record evidence for every listed candidate: location link, why it looks dead
    or stale, exact tool checks run, and any prerequisite commit.
-   Stay silent when clean: report zero findings for clean categories rather
    than inventing speculative style cleanups or flagging active safety valves.
