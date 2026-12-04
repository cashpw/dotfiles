# Test Health Rubric

Apply this rubric when running as a `Critic` or synthesizing
`codebase-tests.md`. Judge the suite by two outcomes: catching real regressions
on critical paths before production, and giving humans and autonomous agents a
fast, trustworthy local oracle. Stay silent on healthy areas.

## 1. Journey and Bug-Escape Coverage

-   **Trace critical journeys to real assertions**: Cross-check each critical
    journey, external contract, and high-stakes seam in `codebase-map.md`
    against actual test assertions so unguarded behavior stands out beyond mere
    line execution.
    -   Prioritize irreversible or high-blast-radius seams (e.g., serving
        ranking or routing logic, wire/proto parsers, ACL or privacy checks,
        destructive mutations, and agent shell or tool boundaries).
-   **Audit recent bug fixes and reverts for missing guardrails**: Inspect
    recent rollback, revert, and bug-fix CLs from recon to see whether fixes
    landed with durable regression tests.
    -   Flag components with repeat production fixes and no regression tests,
        because they prove real bugs escape the existing suite.
-   **Check layer balance across test types**:
    -   Flag inverted pyramids where core domain logic runs only inside slow
        end-to-end or server tests, depriving local edits of a fast unit oracle.
    -   Flag pure-unit suites with zero integration coverage across real
        serialization, config or GCL wiring, storage queries, or RPC boundaries
        where mocks can quietly drift from live backends.
    -   On parsers, codecs, normalizers, state machines, or optimized refactors,
        check whether example tests pair with round-trip, idempotency,
        conservation, or reference-oracle property checks.
    -   On agent and developer-tooling repos, verify deterministic
        orchestration, state transitions, and prompt-building logic sit behind
        faked CLI, subprocess, or LLM seams rather than relying only on live
        model runs.
-   **Scrutinize golden, RecordIO, and replay suites for rubber-stamp drift**:
    -   Check how golden files or replay snapshots are updated (e.g.,
        `--update_goldens` scripts or monolithic expected protos) and whether
        recent CLs regenerate huge opaque diffs without human-readable invariant
        assertions.
    -   Flag golden outputs asserting incidental ordering, timestamps, or
        formatting noise alongside real semantics, because noisy diffs train
        reviewers and agents to rubber-stamp regressions.
-   **Check documented failure and trust-boundary paths**: Anchor edge-case
    checks on the concrete failure modes, invariants, and trust boundaries
    documented in `codebase-map.md` (such as malformed ingress, timeouts and
    cancellations, or fail-closed auth and quota checks) rather than flagging
    generic empty-string nits.

## 2. Signal-to-Noise, Assertion Strength, and Determinism

-   **Separate behavioral checks from smoke tests**: Flag tests that only check
    non-crash execution, `ASSERT_OK` / `err == nil`, or non-empty outputs
    without asserting semantic fields, state transitions, or side effects
    (deferring single-file smoke-test backfill workflows to `coverage`).
-   **Catch pass-for-the-wrong-reason test inputs**: Check whether negative and
    boundary test inputs actually reach the branch under test, flagging
    degenerate inputs or stale setup (such as inverted ranges, identity
    conversions, or dead mock stubs on unused methods) that make tests pass
    trivially.
-   **Spot test theater and rigid mock scripts**:
    -   Flag brittle call-order scripts (`InSequence`, exact call counts on
        internal helpers) and tests mirroring implementation steps rather than
        public contracts, since they break on safe refactors and miss real bugs.
    -   When mock sprawl stems from production logic braided with clocks,
        storage, or RPCs, note the missing seam as a constraint and route the
        production refactoring to `cashpw-codebase-critique`.
-   **Check fixture readability and setup sprawl**: Flag oversized shared test
    harnesses, opaque textproto fixtures, or deep helper chains where a failing
    assertion hides what input triggered it (referring to `unit-test` DAMP
    guidance for cleanup).
-   **Hunt non-determinism at its source**:
    -   Flag `sleep`-based synchronization, ambient wall clocks (`absl::Now`,
        `time.Now`), unseeded randomness, map-order assumptions, hardcoded
        ports, or shared `/tmp` paths that cause intermittent flakes.
    -   Verify stateful and async tests use explicit sync signals, simulated
        clocks, and logged PRNG seeds.
-   **Catch stale or silenced tests**: Flag disabled cases (`DISABLED_`,
    `t.Skip`, `@unittest.skip`, `@Ignore`) lacking an active bug, commented-out
    assertions, and tests exercising deprecated or always-off flag branches.

## 3. Inner-Loop Speed, CI Inclusion, and Flake Drag

-   **Audit `BUILD` test tags and silent CI or sanitizer exclusions**:
    -   Flag `tags` like `manual`, `notap`, `norapid`, `local`, `exclusive`,
        `external`, `requires-net:external`, `noasan`, `notsan`, `nomsan`,
        `nosan`, `noubsan`, or `nozapfhahn`, plus `flaky = True` attributes,
        when they silently drop presubmit, postsubmit, remote Forge caching,
        sanitizer, or coverage signal without an active bug or justified
        resource limit.
    -   Check covering `.blueprint` or `blueprint.textproto` files for
        `test_patterns` exclusions (`-//...`), `test_tag_filter` drops,
        nightly-only `on_demand` gating, and missing sanitizer buildable units.
-   **Separate C++ build/link fan-in from test execution time**:
    -   Compare Sponge build-action duration against test-action duration (and
        check peak memory and input file counts) so heavy link or `testdata`
        fan-in is not misdiagnosed as a slow test body. Note that multi-target
        TAP or Rapid Sponge `build` duration includes queue, analysis, and
        dependency wall-clock time rather than warm local rebuild latency.
    -   Flag unit tests pulling monolithic libraries or giant `data` files that
        bloat build or `testdata` fan-in instead of keeping hermetic test
        execution fast (seconds) and dependencies lean.
-   **Verify a fast local agent oracle exists**: Check whether a routine edit in
    `{target_dir}` has a targeted, hermetic `short` or `moderate` test target
    that gives reliable local signal before remote CI runs.
    -   Flag directories where the only meaningful checks require `long` or
        `eternal` timeouts, external network access, or live backend fixtures.
-   **Diagnose flake hotspots from live history**: Use flake-tracker scores,
    failure clusters, and TAP build-cop status to isolate chronically flaky
    targets, paying attention to config-specific flakes (`--config=tsan`,
    `--compilation_mode=opt`, `--cpu=arm`).
-   **Degrade cleanly when CI history is unavailable**:
    -   When targets sit outside TAP or Rapid (e.g., experimental packages,
        on-demand suites, or unindexed Guitar targets) or CI queries return no
        runs, mark CI history `Unverified` with the exact reason instead of
        guessing.
    -   For production packages, treat missing continuous TAP or CI coverage
        itself as an actionable finding.

## 4. Prioritization and Silence-First Discipline

-   **Weight by churn, stakes, and blast radius**: Rank missing guardrails on
    high-churn or irreversible paths and inner-loop drag on active packages
    above ugly-but-stable tests on dormant code (route those to `Leave Alone`).
-   **Verify claims directly in source and `BUILD`**: Confirm tag suppressions,
    assertion gaps, and fixture coupling in code rather than guessing from
    target names or map prose.
-   **Stay silent when healthy**: Emit zero findings for well-covered journeys,
    right-sized integration suites, or stable flake profiles instead of
    inventing line-coverage quotas or style nits.
