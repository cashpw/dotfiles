---
name: cashpw-codebase-cleanup
description: >-
  Audits a directory to build a deletion and unwind hit list verified against
  callers using cashpw-lead. Use when sweeping for dead code, stale flags,
  deprecated protos, unused build dependencies, or orphaned testdata. Don't use
  for architecture critique, single-commit dependency cleanup, or direct
  deletion.
---

# Codebase cleanup

Audit a target directory for safe subtraction and unwinds based on a verified
system map, then write a hit list ordered by dependency to
`<appDataDir>/brain/<conversation-id>/codebase-cleanup.md`. Stay read-only so
owners can review caller proof and rollout order before any code or config edits
land.

## Step 1: ground in the system map

Check any existing or user-supplied map before running liveness scans so you
know the directory's entry points, intended role, and live wiring first.

### Map discovery and freshness

-   Read any user-supplied map path first, or check
    `<appDataDir>/brain/<conversation-id>/codebase-map.md` and
    `codebase-map-{slug}.md`, to extract `{target_dir}`, `{intended_purpose}`,
    and the recorded `commit_id` (or `git` commit SHA) from its metadata header.
-   Ask one brief question before starting only when both `{target_dir}` and a
    map path are missing, or when `{intended_purpose}` is missing from both the
    prompt and map header (knowing the intended role keeps live fallback or
    admin entry points from looking dead).
-   Verify freshness against `{target_dir}` and the current `commit_id` (or
    `git` commit SHA), refreshing stale sections or regenerating the map when
    local edits changed the same mutable `jj` change or targets differ.

### Initialization and handoff

-   Initialize `scratch/goal.md` and `scratch/state.md` per `cashpw-lead`
    (recording `Active Skill / Plan: cashpw-codebase-cleanup`) when reusing a
    fresh map.
-   Run the codebase map skill (`cashpw-codebase-map`,
    `~/.config/ai/skills/cashpw_codebase_map/SKILL.md`) at the coordinator level
    when no fresh map exists, update `scratch/goal.md` and `scratch/state.md`
    for cleanup, and continue to Step 2 without a separate chat summary covering
    only the map.

## Step 2: orchestrate liveness recon via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation mode at the
coordinator level, making zero repo or external edits. Resolve `{skill_dir}` to
the directory containing this `SKILL.md` and pass concrete absolute paths under
`{skill_dir}/references/...` to spawned subagents.

### Subagent dispatch and inputs

-   Dispatch `TypeName: "self"` `Reader` and `Critic` subagents
    (`Model: "inherit"`, leaf mode) writing two-tier reports to
    `scratch/w{wave}-{phase}-{slug}.md`.
-   Pass `--ignore-working-copy` on parallel `jj` reads to prevent working-copy
    lock stalls.
-   Search the live working tree (for example: `rg`, `jj diff`, or `git diff`)
    when auditing uncommitted edits so local additions and removals show up.
-   Pass these shared inputs to every subagent:
    -   `scratch/goal.md`, `scratch/state.md`, and the verified map path.
    -   `{skill_dir}/references/cleanup-and-liveness-rubric.md`
        ([Cleanup and Liveness Rubric](references/cleanup-and-liveness-rubric.md)).

### Fan-out sizing

-   Use 1 `Reader` or `Critic` on a small single-package directory.
-   Split larger trees across three non-overlapping cleanup slices:
    -   Dead targets, symbols, redundant helpers, build-dependency hygiene, and
        orphaned testdata.
    -   Stale feature flags, deployment or service overrides, unfinished
        migrations, and closed `TODO` issue markers.
    -   An adversarial liveness `Critic` that red-teams deletion candidates
        against dynamic hooks, wire or persisted schemas, and open branches or
        PRs.

## Step 3: verify safety, order dependencies, and deliver

Consolidate subagent reports into a deduplicated hit list ordered by dependency
where every candidate carries explicit verification proof.

### Safety gate and artifact structure

-   Require repo-wide caller proof and all false-positive checks in the rubric
    before placing any item in `Safe 1-Commit Delete`:
    -   Move any item missing full proof to
        `Needs Caller Check / Owner Sign-off`.
-   Open `codebase-cleanup.md` (`UserFacing: true`) with a metadata header
    recording `{target_dir}`, `{intended_purpose}`, audited `commit_id` (or
    `git` commit SHA), and the map path used:
    -   Use `codebase-cleanup-{slug}.md` when an earlier cleanup audit already
        exists in the conversation.
-   Start with a concise executive summary stating rough reclaimable surface
    (targets, flags, branches, dependencies), highest-leverage unwinds, and
    categories confirmed clean.
-   Present the hit list ordered by dependency grouped into the three risk
    buckets defined in Cleanup and Liveness Rubric Section 4
    (`Safe 1-Commit Delete`, `Flag / Migration Unwind`, and
    `Needs Caller Check / Owner Sign-off`), skipping empty buckets and staying
    silent on clean areas.

### Triage routing and delivery

-   Apply Section 4's qualification bars, 4-stage unwind ordering, and
    per-candidate evidence fields (with locations linked per
    `writing-style.md`).
-   End with a triage routing table assigning each item's next step (issue
    tracker for multi-commit unwinds, flag-deprecation workflow, dependency
    cleanup, or direct 1-commit patch).
-   Put bulk inventories, ruled-out false positives, and unverified edges in
    dedicated bottom sections so the top hit list stays scannable.
-   Report concisely in chat: highlight top reclaimable wins, highest-risk
    unwinds, and unverified edges, printing full artifact paths as raw inline
    code rather than markdown links or bare filenames.
