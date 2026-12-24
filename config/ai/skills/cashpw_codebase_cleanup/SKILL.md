---
name: cashpw-codebase-cleanup
description: >-
  Audits a directory to build a deletion and unwind hit list verified against
  callers using cashpw-lead. Use when sweeping for dead code, stale flags,
  deprecated protos, unused build dependencies, or orphaned testdata. Don't use
  for architecture critique (cashpw-codebase-audit), single-commit dependency
  cleanup, or direct deletion.
disable-model-invocation: true
---

# Codebase cleanup

Audit `{target_dir}` for safe subtraction and unwinds grounded in a verified
system map, then write a dependency-ordered hit list to
`<appDataDir>/brain/<conversation-id>/codebase-cleanup.md`. Stay read-only so
owners review caller proof and rollout order before any edits land.

## Step 1: ground in the system map

Reuse the map-grounding and freshness contract in `cashpw-codebase-audit`
(`~/.config/ai/skills/cashpw_codebase_audit/SKILL.md`, `map` mode):

-   Read any user-supplied map or existing `codebase-map.md` /
    `codebase-map-{slug}.md` for `{target_dir}`, `{intended_purpose}` (keeps
    fallback or admin entry points from looking dead), and current `commit_id`
    (or `git` SHA).
-   Run `cashpw-codebase-audit` in `map` mode when no fresh map exists, record
    `Active Skill / Plan: cashpw-codebase-cleanup` in `scratch/goal.md` and
    `scratch/state.md`, and proceed without a map-only chat summary.

## Step 2: orchestrate liveness recon via cashpw-lead

Load `cashpw-lead` (`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation
mode at the coordinator level (zero repo/external edits). Resolve `{skill_dir}`
to this `SKILL.md`'s directory and pass absolute `{skill_dir}/references/...`
paths to flat `TypeName: "self"` leaf `Reader` and `Critic` subagents
(`Model: "inherit"`) writing two-tier reports to
`scratch/w{wave}-{phase}-{slug}.md`:

-   Pass `--ignore-working-copy` on parallel `jj` reads and search the live tree
    (`rg`, `jj diff`, `git diff`) for uncommitted edits.
-   Pass `scratch/goal.md`, `scratch/state.md`, the map, and
    [Cleanup and Liveness Rubric](references/cleanup-and-liveness-rubric.md).
-   Size fan-out to 1 subagent on a small single-package directory, or 3
    non-overlapping slices on larger trees:
    -   Dead targets, symbols, redundant helpers, build-dep hygiene, and
        orphaned testdata.
    -   Stale flags, runtime overrides, unfinished migrations, and closed
        `TODO`s.
    -   An adversarial liveness `Critic` red-teaming candidates against dynamic
        hooks, wire/persisted schemas, and open PRs.

## Step 3: verify safety, order dependencies, and deliver

-   Require repo-wide caller proof and every applicable false-positive guard in
    the rubric before placing any item in `Safe 1-Commit Delete`; demote
    unproven items to `Needs Caller Check / Owner Sign-off`.
-   Open `codebase-cleanup.md` (`UserFacing: true`; `-{slug}` on collision) with
    metadata (`{target_dir}`, `{intended_purpose}`, `commit_id`/`git` SHA, map
    path) and an executive summary (reclaimable surface, top unwinds, clean
    categories).
-   List candidates leaf-first across the rubric's three risk buckets
    (`Safe 1-Commit Delete`, `Flag / Migration Unwind` with 4-stage ordering,
    `Needs Caller Check / Owner Sign-off`), skipping empty buckets and staying
    silent on clean areas.
-   End with triage routing (issue tracker for multi-commit unwinds, flag
    deprecation, dependency cleanup, or 1-commit patch); move bulk inventories,
    ruled-out false positives, and `Unverified` edges to bottom sections.
-   Summarize top wins, highest-risk unwinds, and unverified edges in chat,
    printing full artifact paths as raw inline code.
