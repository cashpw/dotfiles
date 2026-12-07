# Test health rubric

Apply this rubric when running as a `Critic` or synthesizing
`codebase-tests.md`. Judge the suite by two outcomes: catching real regressions
on critical paths before production, and giving humans and autonomous agents a
fast, trustworthy local oracle. Stay silent on healthy areas.

## 1. Coverage for journeys and escaped bugs

### Critical journeys and regression guardrails

-   Cross-check each critical journey, external contract, and high-stakes seam
    in `codebase-map.md` against actual test assertions so unguarded behavior
    stands out beyond mere line execution:
    -   Prioritize irreversible seams or seams with a large blast radius (for
        example: serving ranking or routing logic, wire and schema parsers, ACL
        or privacy checks, destructive mutations, and agent shell or tool
        boundaries).
-   Inspect recent rollback, revert, and bug-fix commits from recon to see
    whether fixes landed with durable regression tests:
    -   Flag components with repeat production fixes and no regression tests,
        because they prove real bugs escape the existing suite.
-   Anchor failure and trust-boundary checks on the concrete failure modes and
    invariants documented in `codebase-map.md` (such as malformed ingress,
    timeouts and cancellations, or fail-closed auth and quota checks) rather
    than flagging generic empty-string nits.

### Layer balance and golden suites

-   Check layer balance across unit, property, and integration tests:
    -   Flag inverted pyramids where core domain logic runs only inside slow
        end-to-end or server tests, depriving local edits of a fast unit oracle.
    -   Flag pure-unit suites with zero integration coverage across real
        serialization, config wiring, storage queries, or RPC boundaries where
        mocks can quietly drift from live backends.
    -   Check whether parsers, codecs, normalizers, state machines, or optimized
        refactors pair example tests with round-trip, idempotency, conservation,
        or property checks against a reference oracle.
    -   Verify deterministic orchestration, state transitions, and
        prompt-building logic in agent and developer-tooling repos sit behind
        faked CLI, subprocess, or LLM seams rather than relying only on live
        model runs.
-   Scrutinize golden and replay suites for unreviewed golden-file drift:
    -   Check how golden files or replay snapshots are updated (for example:
        `--update_goldens` scripts or monolithic expected outputs) and whether
        recent commits regenerate huge opaque diffs without human-readable
        invariant assertions.
    -   Flag golden outputs asserting incidental ordering, timestamps, or
        formatting noise alongside real semantics, because noisy diffs train
        reviewers and agents to approve regressions blindly.

## 2. Signal-to-noise, assertion strength, and determinism

### Assertion quality and implementation coupling

-   Flag smoke tests that only check non-crash execution, `ASSERT_OK` /
    `err == nil`, or non-empty outputs without asserting semantic fields, state
    transitions, or side effects (deferring single-file smoke-test backfill to
    coverage tooling).
-   Verify negative and boundary test inputs actually reach the branch under
    test, flagging degenerate inputs or stale setup (such as inverted ranges,
    identity conversions, or dead mock stubs on unused methods) that make tests
    pass trivially without exercising the intended branch.
-   Spot brittle tests that mirror implementation steps instead of public
    contracts:
    -   Flag rigid call-order scripts (`InSequence`, exact call counts on
        internal helpers) that break on safe refactors and miss real bugs.
    -   Note tangled production logic (braided with clocks, storage, or RPCs) as
        a constraint and route the production refactoring to
        `cashpw-codebase-critique`.

### Fixtures, determinism, and silenced tests

-   Flag oversized shared test harnesses, opaque fixture files, or deep helper
    chains where a failing assertion hides what input triggered it (preferring
    descriptive, meaningful test setups).
-   Hunt non-determinism at its source:
    -   Flag `sleep`-based synchronization, ambient wall clocks
        (`std::chrono::system_clock::now`, `time.Now`, `Date.now`), unseeded
        randomness, map-order assumptions, hardcoded ports, or shared `/tmp`
        paths that cause intermittent flakes.
    -   Verify stateful and async tests use explicit sync signals, simulated
        clocks, and logged PRNG seeds.
-   Flag disabled cases (`DISABLED_`, `t.Skip`, `@unittest.skip`, `@Ignore`)
    lacking an active issue, commented-out assertions, and tests exercising
    deprecated or always-off flag branches.

## 3. Inner-loop speed, CI inclusion, and flake drag

### Tags, workflows, and CI history

-   Audit test tags and silent CI or sanitizer exclusions:
    -   Flag exclusion tags (such as `manual`, `local`, `exclusive`, `external`,
        network-only tags, or sanitizer-skip tags) and flaky-retry attributes
        when they silently drop presubmit, postsubmit, remote build caching,
        sanitizer, or coverage signal without an active issue or justified
        resource limit.
    -   Check covering CI workflow configs for path exclusions, tag-filter
        drops, nightly-only gating, and missing sanitizer jobs.
-   Diagnose flake hotspots from live flake-tracker scores, failure clusters,
    and CI failure history, paying attention to config-specific flakes (for
    example: thread sanitizer, optimized builds, or ARM targets).
-   Degrade cleanly when CI history is unavailable:
    -   Mark CI history `Unverified` with the exact reason instead of guessing
        when targets sit outside continuous CI (for example: experimental
        packages, on-demand suites, or unindexed integration targets) or CI
        queries return no runs.
    -   Treat missing continuous CI coverage on production packages as an
        actionable finding.

### Build fan-in and local oracle speed

-   Separate build and link fan-in from test execution time:
    -   Compare CI build-action duration against test-action duration (and check
        peak memory and input file counts) so heavy link or fixture fan-in is
        not misdiagnosed as a slow test body (noting multi-target CI build
        duration includes queue, analysis, and dependency wall-clock time rather
        than warm local rebuild latency).
    -   Flag unit tests pulling monolithic libraries or giant data files that
        bloat build or fixture fan-in instead of keeping hermetic test execution
        fast (seconds) and dependencies lean.
-   Verify a targeted, hermetic fast local test oracle exists for routine edits
    in `{target_dir}`:
    -   Flag directories where the only meaningful checks require long timeouts,
        external network access, or live backend fixtures.

## 4. Prioritization and discipline for defaulting to silence

-   Weight findings by churn, stakes, and blast radius: rank missing guardrails
    on high-churn or irreversible paths and inner-loop drag on active packages
    above ugly but stable tests on dormant code (route those to `Leave Alone`).
-   Verify tag suppressions, assertion gaps, and fixture coupling directly in
    source and build manifests rather than guessing from target names or map
    prose.
-   Emit zero findings for well-covered journeys, right-sized integration
    suites, or stable flake profiles instead of inventing line-coverage quotas
    or style nits.
