# Cleanup and liveness rubric

Apply in `cashpw-codebase-cleanup` audits. Prioritize verified dead weight that
slows builds, bloats reviews, or misleads agents; stay silent on clean areas or
active safety valves.

## 1. Dead code, targets, build hygiene, and testdata

-   Dead targets, symbols, and fixtures:
    -   Flag binaries/libraries with zero inbound deps in `{target_dir}`, zero
        repo build callers, and zero deployment, service, or CI config wiring.
    -   Flag unreferenced functions, classes, single-impl wrappers, and
        copy-pasted helpers duplicating canonical sibling helpers (checked
        repo-wide).
    -   Flag prod libraries/symbols whose only callers are tests (after
        confirming zero non-test callers repo-wide), and orphaned goldens,
        replay traces, or fixtures unreferenced by any data list, glob, or test
        path string (checking filename and parent dir).
-   Build hygiene and visibility:
    -   Flag re-exports hiding true callers of unused/legacy targets.
    -   Flag unused build deps and stale `#include`/import lines (including
        stale `// IWYU pragma: keep` checked in VCS history) while respecting
        intentional keep comments; warn about link-only risk (header checks miss
        a library defining a symbol declared in another header) and build the
        enclosing reverse-dependency closure on removals.
    -   Flag overbroad public visibility whose callers sit inside one subsystem,
        and mismatched visibility (online-only exposed to offline).

## 2. Stale flags, unfinished migrations, and closed TODO debt

Treat flags and migrations conservatively because live traffic and rollout skew
break naive single-commit deletes.

-   Ramp, holdback, and client lifecycle checks:
    -   Confirm 100% rollout and owner intent, separating fully launched flags
        from permanent 1% or cumulative holdbacks.
    -   Verify chained/downstream flags end-to-end (a 100% child serves 0% if
        its upstream trigger or parent group is below 100%).
    -   Preserve emergency killswitches and capacity-shedding flags unless
        owners confirm retirement.
    -   Respect mobile/desktop client skew (older builds live for weeks/months):
        do not change default values or delete conditional overrides while
        legacy app versions stay active.
-   Overrides, managed configs, and closed debt:
    -   Check both code defaults and live deployment overrides before inlining a
        constant; route generated/checksum-protected flag configs through their
        owning CLI rather than hand-editing.
    -   Flag unfinished V1/V2 migrations (`use_v2_*`, adapters) with closed or
        stalled tracking issues and zero legacy traffic.
    -   Check `TODO` issue IDs for resolved/obsolete/duplicate status, reading
        each resolution first to skip `wontfix` or superseded workarounds.
-   4-stage unwind order for every `Flag / Migration Unwind` candidate (deleting
    a flag while running or rollback binaries read/link it breaks live services
    and trips config-push breakers):
    1.  Finalize launch or remove overrides (Commit 1): match steady state.
    2.  Bake and verify rollout across every serving environment.
    3.  Deprecate flag and delete branch (Commit 2): mark managed flags
        deprecated, inline constants, prune includes, simplify tests; delete
        binary flag definitions only after runtime overrides rolled out.
    4.  Delete newly unreferenced code and flag definitions (Commit 3) once
        serving binaries roll past Commit 2.

## 3. False-positive safety checks

Verify every guard below before `Safe 1-Commit Delete`; otherwise route to
`Needs Caller Check / Owner Sign-off`:

-   Wire/persisted schema fields or enums: never direct-delete without proof
    that no live RPC peer, rollback binary, long-lived client, batch/analytics
    pipeline, or replay/historical DB record decodes that tag; use
    `deprecated = true` first, then `reserved <tag>, "<name>"` after rollout and
    retention clear.
-   Link-time registration (`alwayslink = 1`, `REGISTER_*`, factory registries,
    static initializers) and reflection/dynamic lookups (`DescriptorPool`,
    `FindFieldByName`, `Any` type URLs, string factories, RPC service names,
    dynamic config loading): verify via literal string searches repo-wide.
-   Runtime `data`/asset/glob consumers and cross-language bindings (`.swig`,
    `JNIEXPORT`, `extern "C"`, Cgo, pybind) via symbol substrings.
-   Out-of-repo entry points (`systemd`, cron, hooks, dotfiles, external
    automation), unreferenced telemetry counters (may feed live dashboards/
    alerts), and open PRs/branches naming the symbol or touching `{target_dir}`.

## 4. Risk buckets, order, and evidence

<!-- mdformat off(reason: keep standard GFM table rendering without wrapping) -->

| Risk bucket | Qualification bar | Required details |
| :--- | :--- | :--- |
| `Safe 1-Commit Delete` | Zero repo callers, zero false-positive triggers, zero open PR collisions. | Link, search/build proof, rdeps check. |
| `Flag / Migration Unwind` | Live/ramped flag, override, or dual-path migration needing staged removal. | Commit 1, bake, Commit 2, Commit 3, steady-state, config proof. |
| `Needs Caller Check / Owner Sign-off` | Blocked by wire/storage skew, client skew, holdbacks, killswitches, dynamic hooks, cross-team owners, or missing proof. | Unresolved guard, owner, unblocking check. |

<!-- mdformat on -->

-   Order deletions leaf-first (dead callers/branches/overrides before
    underlying libs/targets/flag definitions). Record location, reason, exact
    tool checks, and prerequisite commit; emit zero findings when clean.
