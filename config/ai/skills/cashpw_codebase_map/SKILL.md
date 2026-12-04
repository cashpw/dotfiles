---
name: cashpw-codebase-map
description: >-
  Maps a codebase directory into an architecture and journey artifact using
  cashpw-lead. Use when documenting layout, abstractions, data flow, APIs, and
  critical journeys. Don't use for code/doc/test/cleanup audits, Socratic
  teaching, symbol lookups, or quick overviews.
---

# Codebase Map

Research a target directory against its intended purpose and write a durable
system map to `<appDataDir>/brain/<conversation-id>/codebase-map.md`. Keep the
map factual and neutral so readers and downstream audit skills can trust what
the code actually does.

## Inputs and Boundary Check

Expect `{target_dir}` and `{intended_purpose}` (1 to 2 sentences describing what
the code is meant to do).

-   Ask one brief question before starting only when `{target_dir}` or
    `{intended_purpose}` is missing.
-   Run a fast read-only recon pass using
    [Recon Recipes](references/recon-recipes.md) alongside directory listings,
    `BUILD`, `OWNERS`, and `README.md` to confirm:
    -   Structural boundaries (`blaze-for-agents query` target inventory, 1-hop
        dependencies, scoped reverse dependencies, public visibility, and test
        targets).
    -   External callers and liveness (`cs` Google3-wide `BUILD` callers plus
        Borg, Boq, and experiment flag wiring).
    -   Temporal churn and scar tissue (recent submitted CLs, reverts or
        workarounds, pending CLs, and status of recurring `TODO(b/...)` bugs).
    -   Uncommitted local CitC edits (`cs --corpus=local --local` from the
        workspace `google3` root when auditing unsubmitted changes).
-   Inspect 1-hop external callers, upstream dependencies, and linked docs
    outside `{target_dir}` when needed to verify contracts and journeys, without
    crawling unrelated packages.
-   Apply a breadth guard on large trees: when `{target_dir}` spans many
    packages or distinct subsystems, map the top-level package layout first and
    ask one brief question to confirm whether to stay at package level or zoom
    into a specific subsystem or journey.

## Orchestration via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation mode at the
coordinator level, making zero repo
or external edits. Resolve `{skill_dir}` to the directory containing the
`SKILL.md` you loaded, and pass concrete absolute paths under
`{skill_dir}/references/...` to spawned subagents.

-   Initialize `scratch/goal.md` and `scratch/state.md` per `cashpw-lead`
    (recording `Active Skill / Plan: cashpw-codebase-map`, or extending the
    existing files when called from downstream audit skills).
-   Record the base `jj` `change_id` and `commit_id` (or `p4base` CL and `HEAD`
    revision outside `jj`) in `scratch/state.md` so in-place edits inside a
    mutable `jj` change are caught as stale.
-   Pass `--ignore-working-copy` on `jj` commands run by parallel read-only
    subagents to prevent `.jj/working_copy/` lock stalls.
-   Dispatch `TypeName: "self"` `Reader` subagents (`Model: "inherit"`, leaf
    mode) that write two-tier reports to `scratch/w{wave}-{phase}-{slug}.md`,
    passing `{skill_dir}/references/recon-recipes.md` when a slice checks
    callers, churn, or live wiring:
    -   Use 1 or 2 `Reader`s for a small, single-package directory.
    -   Split larger trees along non-overlapping code boundaries (entry points
        and external APIs, core logic and state, storage and downstream
        dependencies, tests, or distinct subdirectories) so readers skip
        re-reading the same core files across slices.
-   Trace critical end-to-end journeys across the verified Wave-1 notes
    (directly or via a focused follow-up `Reader`) once component boundaries and
    contracts are grounded.

## What the Map Covers

Start the map with a short metadata header recording `{target_dir}`,
`{intended_purpose}`, and both base `jj` `change_id` and `commit_id` (or
`p4base` CL) so downstream audit runs can verify scope and freshness.

Then cover each dimension below, skipping any heading that truly does not apply:

-   **Plain-English overview**: Open with a short bottom-line summary of what
    the system does before diving into components and journeys.
-   **Intended purpose vs. observed role**: Compare `{intended_purpose}` against
    what entry points, tests, live wiring, and docs show the code actually owns.
-   **Directory structure**: Package layout, binaries, libraries, tests,
    external caller footprint, and how responsibilities split across
    subdirectories.
-   **Architecture and abstractions**: Major components, layering, key
    interfaces or primitives, and why those boundaries exist.
-   **Data structures and data flow**: Core types and schemas, state ownership
    and lifecycle (mutability, persistence, caching), and how data transforms
    end-to-end.
-   **APIs and contracts**: Internal and external entry points (RPC, CLI, proto,
    or library signatures), invariants, error contracts, and external caller or
    dependency constraints.
-   **Critical end-to-end journeys**: Main user and system paths traced from
    trigger through internal stages to outputs, side effects, and failure paths.
-   **Core assumptions**: Explicit and implicit invariants baked into the code
    around concurrency, ordering, scale, trust or auth, lifecycle, idempotency,
    and failure handling.
-   **Churn signals**: High-churn files, past workaround or revert CLs, pending
    migrations, and dead flags or closed `TODO(b/...)` markers.
-   **Downstream gating signals**: Brief factual notes so downstream audit
    skills can gate specialist work cleanly:
    -   Privacy, auth or ACL, PII, or agent-tooling trust seams.
    -   Hot serving, QPS, or latency-sensitive paths (plus any supplied profiles
        or benchmarks).
    -   In-tree doc and agent files (`README.md`, `g3doc/`, `AGENTS.md`,
        playbooks).

## Grounding and Style Rules

-   **Separate facts from judgment**: Document observed mechanics, invariants,
    and factual mismatches neutrally without inserting redesign opinions, so the
    map stays reliable as a shared baseline.
-   **Verify code over comments**: Confirm behavior in implementation bodies,
    tests, and 1-hop callers rather than trusting comments or `README.md` alone,
    noting stale docs where observed.
-   **Separate bulk details cleanly**: Put bulk file or symbol inventories,
    unverified areas, and explicit gaps in dedicated sections at the bottom
    instead of crowding the narrative or filling gaps by inference.
-   **Keep links durable**: Format Google3 code, doc, and line links per
    `writing-style.md`.

## Deliverables

-   Write `<appDataDir>/brain/<conversation-id>/codebase-map.md` as a
    user-facing artifact (`UserFacing: true`), or `codebase-map-{slug}.md`
    (derived from `{target_dir}`) when a map for another directory or parent
    scope already exists in the conversation so earlier maps stay intact.
-   In chat, give a short bottom-line summary (what the codebase actually does,
    key journeys, load-bearing assumptions, churn or liveness highlights, and
    unverified edges).
-   Print the full artifact path in chat as raw inline code (such as
    `<appDataDir>/brain/<conversation-id>/codebase-map.md`), not as a markdown
    link or bare filename.
