# Test health rubric

Apply in `tests` mode. Judge suites by two outcomes: catching regressions on
critical paths before production, and giving humans and agents a fast,
trustworthy local oracle. Stay silent on healthy areas.

## 1. Journey coverage, escaped bugs, and layer balance

-   Cross-check critical journeys, contracts, and irreversible seams in
    `codebase-map.md` (serving ranking/routing, parsers, ACL/privacy,
    destructive mutations, agent shell/tool boundaries) against real assertions
    beyond line execution, anchoring on mapped failure modes (malformed
    ingress, timeouts, fail-closed auth/quotas).
-   Check recent rollback, revert, and bug-fix commits to flag components with
    repeat production fixes and no regression tests.
-   Audit layer balance and golden/replay suites:
    -   Flag inverted pyramids (core logic only in slow E2E tests) and
        pure-unit suites lacking integration coverage over real serialization,
        config wiring, storage queries, or RPC seams.
    -   Check parsers, codecs, normalizers, state machines, and optimized
        refactors for round-trip/idempotency/conservation/oracle property
        checks, and verify agent/tooling orchestration sits behind faked CLI,
        subprocess, or LLM seams rather than live model runs only.
    -   Flag golden/replay suites (`--update_goldens`, monolithic outputs) with
        huge unreviewed diffs lacking invariant assertions or asserting
        incidental ordering/timestamps/formatting.

## 2. Assertion strength, fixtures, and determinism

-   Flag smoke tests checking only non-crash/`ASSERT_OK`/`err == nil` without
    semantic assertions, and degenerate/vacuous negative or boundary tests
    (inverted ranges, identity conversions, dead stubs) passing without hitting
    the target branch.
-   Flag brittle tests mirroring internal call order (`InSequence`, exact call
    counts); route production test-seam refactors to `critique` mode.
-   Flag oversized shared harnesses, opaque fixtures, or deep helper chains
    hiding the triggering input.
-   Flag non-determinism: `sleep`, ambient wall clocks
    (`std::chrono::system_clock::now`, `time.Now`, `Date.now`), unseeded RNG,
    map-order assumptions, hardcoded ports, shared `/tmp` paths; verify sync
    signals, simulated clocks, and logged PRNG seeds.
-   Flag disabled tests (`DISABLED_`, `t.Skip`, `@unittest.skip`, `@Ignore`)
    lacking an active issue, commented-out assertions, and deprecated/always-off
    flag tests.

## 3. Inner-loop speed, CI inclusion, and flake drag

-   Flag exclusion tags (`manual`, `local`, `exclusive`, `external`,
    network-only, sanitizer-skip) and flaky-retry attributes silently dropping
    presubmit, postsubmit, remote caching, sanitizer, or coverage signal
    without an active issue or resource justification; check CI configs for
    path exclusions, tag-filter drops, nightly gating, and missing sanitizers.
-   Diagnose flake hotspots from flake-tracker scores, clusters, and CI
    history, watching config-specific flakes (TSAN, optimized, ARM). Mark
    unavailable CI history `Unverified` with exact reason; flag missing
    continuous CI on prod packages.
-   Separate build/link fan-in from test runtime (comparing CI build vs. test
    timing, peak memory, input counts; note multi-target CI build timing
    includes queue/analysis wall-clock), flagging unit tests pulling monolithic
    libs or giant fixtures. Verify a fast hermetic local oracle exists instead
    of only long/network/live-backend suites.

## 4. Prioritization and silence

-   Rank missing guardrails on high-churn/irreversible paths and active
    inner-loop drag above ugly stable tests on dormant code (`Leave Alone`).
-   Verify claims directly in source and build manifests; emit zero findings on
    healthy suites rather than inventing coverage quotas or nits.
