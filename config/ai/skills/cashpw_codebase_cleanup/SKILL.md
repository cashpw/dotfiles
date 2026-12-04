---
name: cashpw-codebase-cleanup
description: >-
  Audits a directory to build a caller-verified deletion and unwind hit list
  using cashpw-lead. Use when sweeping for dead code, stale flags, deprecated
  protos, unused BUILD deps, or orphaned testdata. Don't use for architecture
  critique, single-CL build-cleaner, or direct deletion.
---

# Codebase Cleanup

Audit a target directory for safe subtraction and unwinds based on a verified
system map, then write a dependency-ordered hit list to
`<appDataDir>/brain/<conversation-id>/codebase-cleanup.md`. Stay read-only so
owners can review caller proof and rollout order before any code or config edits
land.

## Step 1: Ground in the System Map

Check any existing or user-supplied map before running liveness scans so you
know the directory's entry points, intended role, and live wiring first.

-   Read any user-supplied map path first, or check
    `<appDataDir>/brain/<conversation-id>/codebase-map.md` and
    `codebase-map-{slug}.md`, to extract `{target_dir}`, `{intended_purpose}`,
    and the recorded `commit_id` (or `p4base` CL) from its metadata header.
-   Ask one brief question before starting only when both `{target_dir}` and a
    map path are missing, or when `{intended_purpose}` is missing from both the
    prompt and map header (knowing the intended role keeps live fallback or
    admin entry points from looking dead).
-   Check freshness against `{target_dir}` and the current `commit_id` (or
    `p4base` CL), refreshing stale sections or regenerating the map when local
    edits changed the same mutable `jj` change or targets differ.
-   When reusing a fresh map, initialize `scratch/goal.md` and
    `scratch/state.md` per `cashpw-lead` (recording
    `Active Skill / Plan: cashpw-codebase-cleanup`).
-   When no fresh map exists, run the codebase map skill
    (`cashpw-codebase-map`, `~/.config/ai/skills/cashpw_codebase_map/SKILL.md`)
    at the coordinator level, update `scratch/goal.md`
    and `scratch/state.md` for cleanup, and continue to Step 2 without a
    separate map-only chat summary.

## Step 2: Orchestrate Liveness Recon via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation mode at the
coordinator level, making zero repo
or external edits. Resolve `{skill_dir}` to the directory containing this
`SKILL.md` and pass concrete absolute paths under `{skill_dir}/references/...`
to spawned subagents.

-   Dispatch `TypeName: "self"` `Reader` and `Critic` subagents
    (`Model: "inherit"`, leaf mode) writing two-tier reports to
    `scratch/w{wave}-{phase}-{slug}.md`.
-   Pass `--ignore-working-copy` on parallel `jj` reads to prevent working-copy
    lock stalls.
-   Add `--corpus=local --local` on Code Search queries when auditing
    uncommitted CitC edits so local additions and removals show up.
-   Pass these shared inputs to every subagent:
    -   `scratch/goal.md`, `scratch/state.md`, and the verified map path.
    -   `{skill_dir}/references/cleanup-and-liveness-rubric.md`
        ([Cleanup and Liveness Rubric](references/cleanup-and-liveness-rubric.md)).
    -   `{skill_dir}/references/cleanup-recon-recipes.md`
        ([Cleanup Recon Recipes](references/cleanup-recon-recipes.md)) plus the
        shared recon recipes
        (`~/.config/ai/skills/cashpw_codebase_map/references/recon-recipes.md`).
-   Size the fan-out to the directory:
    -   Use 1 `Reader` or `Critic` on a small single-package directory.
    -   Split larger trees across non-overlapping cleanup slices:
        -   Dead targets, symbols, redundant helpers, `BUILD` hygiene, and
            orphaned testdata.
        -   Stale flags, Borg or Boq overrides, unfinished migrations, and
            closed `TODO(b/...)` or `TODO: b/...` bugs.
        -   An adversarial liveness `Critic` that red-teams deletion candidates
            against dynamic hooks, wire or persisted protos, and pending CLs.

## Step 3: Verify Safety, Order Dependencies, and Deliver

Consolidate subagent reports into a deduplicated, dependency-ordered hit list
where every candidate carries explicit verification proof.

-   Require dual-corpus caller proof and all false-positive checks in the rubric
    before placing any item in `Safe 1-CL Delete`; move anything missing proof
    to `Needs Caller Check / Owner Sign-off`.
-   Open `codebase-cleanup.md` (or `codebase-cleanup-{slug}.md` when an earlier
    cleanup audit exists in the conversation; `UserFacing: true`) with a
    metadata header recording `{target_dir}`, `{intended_purpose}`, audited
    `commit_id` (or `p4base` CL), and the map path used.
-   Start with a concise executive summary stating rough reclaimable surface
    (targets, flags, branches, deps), highest-leverage unwinds, and categories
    confirmed clean.
-   Present the dependency-ordered hit list grouped into the three risk buckets
    defined in Cleanup and Liveness Rubric Section 4 (`Safe 1-CL Delete`,
    `Flag / Migration Unwind`, and `Needs Caller Check / Owner Sign-off`),
    skipping empty buckets and staying silent on clean areas.
-   Apply Section 4's qualification bars, 4-stage unwind ordering, and
    per-candidate evidence fields (with locations linked per
    `writing-style.md`).
-   End with a Triage Routing Table assigning each item's next step
    (`cashpw-tasks` for multi-CL unwinds, `mendel` for Mendel study or flag
    deprecation, `build-cleaner` for `BUILD` dep cleanup, or direct 1-CL patch).
-   Put bulk inventories, ruled-out false positives, and unverified edges in
    dedicated bottom sections so the top hit list stays scannable.
-   Report concisely in chat: highlight top reclaimable wins, highest-risk
    unwinds, and unverified edges, printing full artifact paths as raw inline
    code rather than markdown links or bare filenames.
