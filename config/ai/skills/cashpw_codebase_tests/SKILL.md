---
name: cashpw-codebase-tests
description: >-
  Audits a codebase directory's test suite health against its system map using
  cashpw-lead. Use when evaluating journey coverage, test balance, mock sprawl,
  CI exclusions, or flaky/slow suites. Don't use for writing unit tests, line
  coverage, commit test selection, or debugging failures.
---

# Codebase tests audit

Evaluate how reliably and quickly a directory's test suite protects its
`{intended_purpose}` based on a verified system map, and deliver
`<appDataDir>/brain/<conversation-id>/codebase-tests.md`.

## Step 1: ground in the system map

Check any existing or user-supplied map before auditing tests so coverage and
risk judgments anchor on verified journeys and contracts.

### Map discovery and freshness

-   Read any user-supplied map path first, or check
    `<appDataDir>/brain/<conversation-id>/codebase-map.md` and
    `codebase-map-{slug}.md` for `{target_dir}`, `{intended_purpose}`, and the
    recorded `commit_id` (or `git` commit SHA).
-   Ask one brief question before starting only when `{intended_purpose}` is
    missing from both the prompt and map header, or when both `{target_dir}` and
    a map path are missing.
-   Verify freshness against both `{target_dir}` and the current `commit_id` (or
    `git` commit SHA), refreshing stale sections or regenerating the map when
    edits occurred inside the same mutable `jj` change or targets differ.

### Initialization and handoff

-   Initialize `scratch/goal.md` and `scratch/state.md` per `cashpw-lead`
    (recording `Active Skill / Plan: cashpw-codebase-tests`) when reusing a
    verified map.
-   Run the codebase map skill (`cashpw-codebase-map`,
    `~/.config/ai/skills/cashpw_codebase_map/SKILL.md`) at the coordinator level
    when no valid map exists yet, update `scratch/goal.md` and
    `scratch/state.md` for test auditing, and proceed to Step 2 without a
    separate chat summary covering only the map.

## Step 2: orchestrate test audit via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation mode at the
coordinator level, making zero repo or external edits. Resolve `{skill_dir}` to
the directory containing the `SKILL.md` you loaded, and pass concrete absolute
paths under `{skill_dir}/references/...` to spawned subagents.

### Wave-1 recon and hygiene

-   Pass `--ignore-working-copy` on parallel `jj` reads to prevent
    `.jj/working_copy/` lock stalls, and search the live working tree (for
    example: `rg`, `jj diff`, or `git diff`) when auditing uncommitted changes
    so local edits appear in results.
-   Run Wave-1 recon (directly for a small single-package directory, or via a
    `TypeName: "self"` `Reader` subagent in leaf mode) over test manifests, CI
    configs, and VCS history:
    -   Gather test tags, skip or flaky markers, timeout tiers, CI workflow
        inclusion, flake-tracker stability data (when available), build vs. run
        timing, and recent bug-fix or revert commit diffstats (running
        build-tool queries serially per workspace and marking unavailable CI
        history `Unverified` per the rubric).

### Critic dispatch and fan-out

-   Dispatch `TypeName: "self"` `Critic` subagents (`Model: "inherit"`, leaf
    mode) writing two-tier reports to `scratch/w{wave}-{phase}-{slug}.md`,
    passing:
    -   `scratch/goal.md`, `scratch/state.md`, the verified map path, and the
        Wave-1 test recon notes.
    -   `{skill_dir}/references/test-health-rubric.md`
        ([Test Health Rubric](references/test-health-rubric.md)).
-   Use 1 `Critic` for a small single-package target, or split larger trees
    across 2-3 parallel `Critic` lenses:
    -   Coverage for critical journeys, irreversible seams, and escaped bugs.
    -   Assertion strength, brittle tests coupled to the implementation,
        fixtures, and determinism.
    -   Inner-loop speed, test exclusion tags, CI inclusion, and flake drag.

## Step 3: synthesize, ground fixes, and deliver

Consolidate critic reports into deduplicated, ranked findings grounded in actual
test targets, build configs, commits, and test source.

### Scope and artifact structure

-   Keep production redesign out of scope: note tangled I/O or missing test
    seams when they block clean tests, and point to `cashpw-codebase-critique`
    when architectural refactoring is needed first.
-   Open `codebase-tests.md` (`UserFacing: true`) with a metadata header
    recording `{target_dir}`, `{intended_purpose}`, audited `commit_id` (or
    `git` commit SHA), and the map path used:
    -   Use `codebase-tests-{slug}.md` when an earlier test audit already exists
        in the conversation.
-   Open with an executive summary stating overall verification confidence, fast
    local oracle readiness (whether humans and agents get a fast, hermetic local
    signal), CI and flake posture, and top verification gaps.
-   Rank the highest-impact findings (or zero when healthy):
    -   Describe the failure mode or iteration drag (what regressions can slip
        through or what slows local and CI loops).
    -   Cite verified test targets, exclusion tags, commits, or flake and timing
        records linked per `writing-style.md`.
    -   Propose a directional fix (guardrail test, determinism seam, CI or tag
        fix, or test cleanup) with trade-offs.

### Triage routing

End with a triage routing table classifying each top finding into one bucket:

-   `Add Guardrail`: missing journey, seam, or escape regression test (issue
    tracker or direct test commit).
-   `Deflake / Speed Up`: flaky tests, heavy build or testdata fan-in, or
    silently excluded CI or sanitizer suites (issue tracker or CI config fix).
-   `Refactor / Prune`: brittle mock scripts, weak smoke tests, unreviewed
    golden updates, or sprawling fixtures (issue tracker or direct refactor).
-   `Leave Alone`: stable, fast, low-churn legacy tests where rewrite risk
    outweighs maintenance cost.

### Silence and delivery

-   Report zero findings for well-covered journeys or clean flake profiles
    instead of inventing coverage quotas or nits.
-   Place full test inventories, tag or flake tables, and `Unverified` CI checks
    in dedicated bottom sections.
-   Report concisely in chat: share the bottom-line verification posture, local
    oracle readiness, and top findings, printing the full artifact path as raw
    inline code rather than a markdown link or bare filename.
