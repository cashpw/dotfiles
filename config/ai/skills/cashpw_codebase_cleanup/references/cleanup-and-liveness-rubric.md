# Cleanup and Liveness Rubric

Apply this rubric when auditing a codebase directory for safe deletion and
unwind work. Prioritize verified, high-leverage dead weight that slows builds,
bloats reviews, or misleads agents, and stay silent on clean areas or actively
maintained code.

## 1. Dead Code, Targets, BUILD Hygiene, and Testdata

-   **Unreferenced binaries and libraries**: Flag targets with zero inbound
    dependencies in `{target_dir}`, zero callers in Google3 `BUILD` files, and
    zero production wiring across Borg, Boq, Rapid, or CDPush configs in both
    `google3` and non-`google3` Piper corpora.
-   **Unreferenced symbols and redundant forked helpers**: Flag functions,
    classes, single-implementation wrappers, and copy-pasted utilities that have
    zero callers or duplicate a canonical helper already used by sibling code
    (verify callers repo-wide rather than only inside `{target_dir}`).
-   **Test-only dead production code**: Flag production libraries or symbols
    whose only remaining reverse dependencies or callers are `*_test` rules
    (after confirming zero non-test callers across both Piper corpora).
-   **Unused `BUILD` `exports`**: Flag `exports` attributes that re-export
    unused or legacy targets because transitive re-exports hide true callers and
    block later target removal.
-   **Unused `BUILD` `deps` and stale `#include`s**:
    -   Flag dead `deps` alongside unused `#include` lines (including stale
        `// IWYU pragma: keep` comments carried over from branched files,
        verified via `g4 filelog`) while respecting intentional
        `# buildcleaner: keep` trailing comments that document non-header
        dependencies.
    -   Note link-only risk when routing dep removals to `build-cleaner`:
        header-based checks miss a library that only defines a symbol declared
        in another header, so removing it passes local package tests and breaks
        downstream binaries at link time. Recommend building the enclosing
        reverse-dependency closure when executing removals.
-   **Overbroad `//visibility:public` or mismatched `package_group`
    visibility**: Flag internal packages set to `//visibility:public` whose
    actual callers sit inside one team or subsystem, and note mismatched
    `package_group` grants (e.g., an online-only library visible to offline
    packages); tightening visibility prevents external or incompatible callers
    from calcifying against internal seams.
-   **Orphaned testdata and fixtures**: Flag golden files, RecordIO traces, and
    textproto fixtures not referenced by any `data = [...]`, `filegroup`,
    `glob(...)`, or test path string (check both exact filenames and parent
    directory references before flagging).

## 2. Stale Flags, Unfinished Migrations, and Closed TODO Debt

Treat flags and dual-path migrations conservatively because live traffic and
rollout skew make single-CL deletion dangerous.

-   **Separate 100%-launched flags from 99% holdbacks**: Do not assume a
    99%-ramped flag is done; high-QPS serving stacks often keep a permanent 1%
    or cumulative holdback arm for long-term quality tracking. Confirm 100% ramp
    and owner intent before recommending unwind.
-   **Check downstream triggered studies (`only_if_triggered = true`)**: A
    downstream study or grouped arm allocated to `1000` mods (100% of its layer)
    still serves 0% effective traffic if its upstream trigger or parent `Group`
    is not at 100%. Verify launch status via
    `mendel-ai launch finalize --dry_run` rather than trusting raw mod counts.
-   **Preserve emergency killswitches**: Operational breakers and capacity
    shedding flags kept at default for incident response are load-bearing safety
    valves, not dead code. Leave them alone unless owners confirm retirement.
-   **Respect mobile client lifecycles**: Legacy Android and iOS builds stay
    live in the field for weeks or months; modifying `default_value` or
    deleting `conditional_values` on mobile client flags breaks older app
    versions.
-   **Check Borg and Boq `.gcl` / `.borg` overrides**: A binary flag whose code
    default looks unused can still be overridden per cell or job in `.borg` or
    `.gcl` files (including outside `google3/`). Verify both code defaults and
    live overrides before picking the constant to inline.
-   **Respect generated experiment configs**: Features paired with generated
    settings/checksum `.gcl` files break if hand-edited; route their unwind
    through the owning flag-management CLI via the `mendel` skill.
-   **Surface unfinished V1/V2 migrations**: Flag dual implementations,
    compatibility adapters, or `use_v2_*` branches whose tracking bug is closed
    or stalled and whose legacy arm carries zero traffic.
-   **Enforce multi-CL unwind ordering**:
    -   Deleting a flag definition while running or rollback binaries still read
        or link it breaks live servers. For Mendel flags, `gcl_experiments_node`
        codegen links every non-deprecated flag in `features/` even when no
        source reads it, so deleting the `.gcl` stanza early causes
        `"Default value of undefined flag requested"` and trips the CDPush
        circuit breaker.
    -   Order every `Flag / Migration Unwind` candidate across four stages:
        1.  **CL 1 (Finalize launch or remove override)**: Finalize a 100%
            Mendel launch (or delete a 0% study or Borg `.gcl` override) so
            config matches the steady-state value.
        2.  **Bake and verify rollout**: Confirm CL 1 reached every serving
            environment (CDPush or binary rollout via `cl_status_cli`) before
            removing branches.
        3.  **CL 2 (Deprecate flag and delete branch)**:
            -   **Mendel flags**: Set `phase = DEPRECATED` (halting compile-time
                codegen without runtime skew), inline the steady-state constant
                in code and templates, prune `flagset` includes, and simplify
                tests.
            -   **Binary flags**: Remove flag reads and dead branches, removing
                the flag definition only after Borg or GCL overrides are gone
                and rolled out.
        4.  **CL 3 (Delete newly unreferenced code and GCL entity)**: Remove
            libraries and targets left unreferenced after CL 2, and let
            automated flag cleanup remove deprecated Mendel `.gcl` stanzas once
            serving binaries roll past CL 2.
-   **Audit closed `TODO(b/...)` and `TODO: b/...` markers**: Batch-check
    referenced bug IDs to find `FIXED`, `OBSOLETE`, or `DUPLICATE` bugs still
    guarding shims or workarounds. Read the bug resolution before recommending
    deletion so you do not remove a workaround that was closed as `WONTFIX` or
    superseded by a different tracking bug.

## 3. False-Positive Safety Checks

Verify every applicable guard below before placing any item in
`Safe 1-CL Delete`. If a guard applies or cannot be disproved with concrete tool
evidence, route the candidate to `Needs Caller Check / Owner Sign-off`.

-   **Wire and persisted `.proto` fields and enum values**:
    -   Never place wire-transmitted or persisted proto fields or enum values in
        `Safe 1-CL Delete` without proof that no live RPC peer, rollback binary,
        long-lived mobile client, batch or analytics pipeline, or RecordIO
        replay and historical Spanner or Bigtable data still decodes that tag.
    -   Recommend `deprecated = true` first, followed by
        `reserved <tag>, "<name>"` after rollout and data retention windows
        clear, so field numbers are not accidentally reused.
-   **Link-time registration (`alwayslink = 1`, `REGISTER_*`)**: Targets with
    `alwayslink = 1`, `REGISTER_*` macros, factory registries, or global static
    initializers run at startup with zero direct symbol calls. Verify registry
    keys and callers across both corpora before calling the target dead.
-   **Reflection and dynamic string lookup**: Protobuf reflection
    (`DescriptorPool`, `FindFieldByName`, `Any` type URLs), string-keyed
    factories, RPC service names, and dynamic textproto or config loading hide
    callers from symbol search. Run literal string searches across both corpora.
-   **`BUILD` `data = [...]`, runfiles, and `filegroup` consumers**: Binaries,
    scripts, templates, and fixtures can be loaded at runtime from runfiles via
    `data`, `filegroup`, or `glob(...)` without appearing in `deps` or imports.
-   **Cross-language bindings (CLIF, SWIG, JNI, Cgo, pybind)**: C++ symbols with
    zero C++ callers may still be exported to Python, Java, or Go via `.clif`,
    `.swig`, `py_clif_cc`, `JNIEXPORT`, or `extern "C"` wrappers. Check binding
    files and symbol substrings before marking internal C++ APIs dead.
-   **Off-Piper runtime callers**: Operational, agent, or personal tools and
    scripts invoked by `systemd` user timers or services, cron, Jetski hooks,
    dotfiles, or Capsule automation have zero Piper callers; verify those
    off-Piper entry points or route to `Needs Caller Check / Owner Sign-off`.
-   **Streamz, Monarch, and Automon telemetry counters**: Counters registered at
    runtime can feed web dashboards, alerts, or ad-hoc queries outside Piper.
    Piper-unreferenced metrics still require a live Monarch or Automon check or
    owner sign-off, so route them to `Needs Caller Check / Owner Sign-off`.
-   **Pending in-flight CLs**: A symbol, flag, or library with zero callers at
    `HEAD` may be freshly landed scaffolding for an active review in flight.
    Check pending Critique CLs touching `{target_dir}` or naming the symbol
    before flagging it as abandoned.

## 4. Risk Buckets, Dependency Order, and Evidence Contract

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

| Risk Bucket | Qualification Bar | Required Output Details |
| :--- | :--- | :--- |
| `Safe 1-CL Delete` | Zero callers in `google3` and default Piper corpora, zero false-positive triggers, zero pending CL collisions. | Exact link, dual-corpus `cs` and Blaze evidence, and any reverse-dep build check. |
| `Flag / Migration Unwind` | Live or ramped flag, Borg override, or dual-path migration needing sequenced removal. | Explicit CL 1 → bake → CL 2 → CL 3 steps, steady-state value, and Mendel/override proof. |
| `Needs Caller Check / Owner Sign-off` | Blocked by proto wire/persistence skew, mobile clients, 99% holdbacks, killswitches, `alwayslink`/reflection/bindings, cross-team `OWNERS`, or incomplete tool proof. | Specific unresolved guard, owner or team to confirm, and exact check needed to unblock. |

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

-   **Order deletions leaf-first**: List dead callers, branches, and overrides
    before the libraries, targets, or flag definitions they depend on so working
    down the hit list never creates broken intermediate states.
-   **Record evidence per candidate**: Every listed item includes its location
    link, why it looks dead or stale, the exact tool checks run (including
    dual-corpus coverage), and any prerequisite CL.
-   **Stay silent when clean**: Report zero findings for clean categories rather
    than inventing speculative style cleanups or flagging active safety valves.
