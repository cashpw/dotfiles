---
name: cashpw-codebase-tests
description: >-
  Audits a codebase directory's test suite health against its system map using
  cashpw-lead. Use when evaluating journey coverage, test balance, mock sprawl,
  CI exclusions, or flaky/slow suites. Don't use for writing unit tests, line
  coverage, CL test selection, or debugging failures.
---

# Codebase Tests Audit

Evaluate how reliably and quickly a directory's test suite protects its
`{intended_purpose}` based on a verified system map, and deliver
`<appDataDir>/brain/<conversation-id>/codebase-tests.md`.

## Step 1: Ground in the System Map

Check any existing or user-supplied map before auditing tests so coverage and
risk judgments anchor on verified journeys and contracts.

-   Read any user-supplied map path first, or check
    `<appDataDir>/brain/<conversation-id>/codebase-map.md` and
    `codebase-map-{slug}.md` for `{target_dir}`, `{intended_purpose}`, and the
    recorded `commit_id` (or `p4base` CL).
-   Ask one brief question before starting only when `{intended_purpose}` is
    missing from both the prompt and map header, or when both `{target_dir}` and
    a map path are missing.
-   Verify freshness against both `{target_dir}` and the current `commit_id` (or
    `p4base` CL), refreshing stale sections or regenerating the map when edits
    occurred inside the same mutable `jj` change or targets differ.
-   When reusing a verified map, initialize `scratch/goal.md` and
    `scratch/state.md` per `cashpw-lead` (recording
    `Active Skill / Plan: cashpw-codebase-tests`).
-   When no valid map exists yet, run the codebase map skill
    (`cashpw-codebase-map`, `~/.config/ai/skills/cashpw_codebase_map/SKILL.md`)
    at the coordinator level, update `scratch/goal.md`
    and `scratch/state.md` for test auditing, and proceed to Step 2 without a
    separate map-only chat summary.

## Step 2: Orchestrate Test Audit via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation mode at the
coordinator level, making zero repo
or external edits. Resolve `{skill_dir}` to the directory containing the
`SKILL.md` you loaded, and pass concrete absolute paths under
`{skill_dir}/references/...` to spawned subagents.

-   Pass `--ignore-working-copy` on parallel `jj` reads to prevent
    `.jj/working_copy/` lock stalls, and `--corpus=local --local` on `cs`
    queries when auditing uncommitted CitC changes so local edits appear in
    results.
-   Run Wave-1 recon (directly for a small single-package directory, or via a
    `TypeName: "self"` `Reader` subagent in leaf mode) using
    [Test Recon Recipes](references/test-recon-recipes.md) alongside shared
    recon recipes
    (`~/.config/ai/skills/cashpw_codebase_map/references/recon-recipes.md`):
    -   Gather test `tags`, `flaky` attributes, `size`/`timeout` tiers, TAP
        blueprint inclusion, flake-tracker stability data, postsubmit
        build-vs-run timing, and bug-fix or revert CL diffstats (running Blaze
        queries serially per workspace and degrading unavailable CI history per
        the rubric and recipe signals).
-   Dispatch `TypeName: "self"` `Critic` subagents (`Model: "inherit"`, leaf
    mode) writing two-tier reports to `scratch/w{wave}-{phase}-{slug}.md`,
    passing:
    -   `scratch/goal.md`, `scratch/state.md`, the verified map path, and the
        Wave-1 test recon notes.
    -   `{skill_dir}/references/test-health-rubric.md`
        ([Test Health Rubric](references/test-health-rubric.md)).
    -   Relevant installed Google3 skills when their domain applies
        (`unit-test`, `coverage`, `tap`, `sponge`, `test-fusion`).
-   Use 1 `Critic` for a small single-package target, or split larger trees
    across 2 to 3 parallel `Critic` lenses:
    -   Critical journey, irreversible seam, and bug-escape coverage.
    -   Assertion strength, test theater, fixtures, and determinism.
    -   Inner-loop speed, `BUILD` test tags, CI inclusion, and flake drag.

## Step 3: Synthesize, Ground Fixes, and Deliver

Consolidate critic reports into deduplicated, ranked findings grounded in actual
targets, `BUILD` rules, CLs, and test source.

-   **Keep production redesign out of scope**: Note tangled I/O or missing test
    seams when they block clean tests, and point to `cashpw-codebase-critique`
    when architectural refactoring is needed first.
-   **Write a metadata header**: Open `codebase-tests.md` (or
    `codebase-tests-{slug}.md` when an earlier test audit exists in the
    conversation; `UserFacing: true`) with `{target_dir}`, `{intended_purpose}`,
    audited `commit_id` (or `p4base` CL), and the map path used.
-   **Open with an executive summary**: State overall verification confidence,
    fast local oracle readiness (whether humans and agents get a fast, hermetic
    local signal), CI and flake posture, and top verification gaps.
-   **Present at most 5 to 8 ranked findings (or fewer when healthy)**:
    -   **Failure mode or drag**: What regressions can slip through or what
        slows human and agent iteration.
    -   **Evidence**: Verified test targets, `BUILD` tags, CLs, or flake and
        timing records linked per `writing-style.md`.
    -   **Directional fix**: Concrete guardrail test, determinism seam,
        tag/blueprint fix, or test cleanup with trade-offs.
-   **End with a Triage Routing Table**: Classify each top finding as:
    -   `Add Guardrail`: missing journey, seam, or escape regression test
        (`cashpw-tasks` or direct test CL via `unit-test`).
    -   `Deflake / Speed Up`: flaky tests, heavy build/testdata fan-in, or
        silently excluded CI/sanitizer tags (`cashpw-tasks` or `tap`).
    -   `Refactor / Prune`: brittle mock scripts, weak smoke tests,
        rubber-stamped goldens, or sprawling fixtures (`cashpw-tasks` or
        `unit-test`).
    -   `Leave Alone`: stable, fast, low-churn legacy tests where rewrite risk
        outweighs maintenance cost.
-   **Stay silent when healthy**: Report zero findings for well-covered journeys
    or clean flake profiles instead of inventing coverage quotas or nits.
-   **Separate bulk and uncertain details**: Place full test inventories, tag or
    flake tables, and `Unverified` CI checks in dedicated bottom sections.
-   **Report concisely in chat**: Share the bottom-line verification posture,
    local oracle readiness, and top findings, printing the full artifact path as
    raw inline code rather than a markdown link or bare filename.
