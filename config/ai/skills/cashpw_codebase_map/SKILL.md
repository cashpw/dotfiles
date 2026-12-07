---
name: cashpw-codebase-map
description: >-
  Maps a codebase directory into an architecture and journey artifact using
  cashpw-lead. Use when documenting layout, abstractions, data flow, APIs, and
  critical journeys. Don't use for code/doc/test/cleanup audits, Socratic
  teaching, symbol lookups, or quick overviews.
---

# Codebase map

Research a target directory against its intended purpose and write a durable
system map to `<appDataDir>/brain/<conversation-id>/codebase-map.md`. Keep the
map factual and neutral so readers and downstream audit skills can trust what
the code actually does.

## Inputs and boundary check

Expect `{target_dir}` and `{intended_purpose}` (1-2 sentences describing what
the code is meant to do).

-   Ask one brief question before starting only when `{target_dir}` or
    `{intended_purpose}` is missing.
-   Run a fast read-only recon pass using directory listings, build manifests
    (such as `Cargo.toml`, `go.mod`, `package.json`, `Makefile`, or `BUILD`),
    `README.md`, repo-wide search (`rg`), and VCS history (`jj log` or
    `git log`) to confirm:
    -   Structural boundaries (packages or build targets, 1-hop dependencies,
        reverse dependencies, public surfaces, and test suites).
    -   External callers and liveness (repo-wide callers plus deployment
        configs, service units, CI workflows, and feature flags).
    -   Temporal churn and past reverts or workarounds (recent commits, reverts,
        open branches or PRs, and recurring `TODO` issue markers).
    -   Uncommitted local edits (`jj diff` or `git diff` when auditing
        working-copy changes).
-   Inspect 1-hop external callers, upstream dependencies, and linked docs
    outside `{target_dir}` when needed to verify contracts and journeys, without
    crawling unrelated packages.
-   Map the top-level package layout first when `{target_dir}` spans multiple
    packages or distinct subsystems, then ask one brief question to confirm
    whether to stay at package level or zoom into one subsystem or journey.

## Orchestration via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation mode at the
coordinator level, making zero repo or external edits. Resolve `{skill_dir}` to
the directory containing the `SKILL.md` you loaded, and pass concrete absolute
paths under `{skill_dir}/references/...` to spawned subagents when reference
files are present.

### Working memory and VCS hygiene

-   Initialize `scratch/goal.md` and `scratch/state.md` per `cashpw-lead`
    (recording `Active Skill / Plan: cashpw-codebase-map`, or extending existing
    files when called from downstream audit skills).
-   Record the base `jj` `change_id` and `commit_id` (or `git` commit SHA
    outside `jj`) in `scratch/state.md` so in-place edits inside a mutable `jj`
    change are caught as stale.
-   Pass `--ignore-working-copy` on `jj` commands run by parallel read-only
    subagents to prevent `.jj/working_copy/` lock stalls.

### Reader fan-out and journey tracing

-   Dispatch `TypeName: "self"` `Reader` subagents (`Model: "inherit"`, leaf
    mode) that write two-tier reports to `scratch/w{wave}-{phase}-{slug}.md`:
    -   Use 1-2 `Reader`s for a small, single-package directory.
    -   Split larger trees along non-overlapping code boundaries (entry points
        and external APIs, core logic and state, storage and downstream
        dependencies, tests, or distinct subdirectories) so readers skip
        re-reading the same core files across slices.
-   Trace critical end-to-end journeys across the verified Wave-1 notes
    (directly or via a focused follow-up `Reader`) once component boundaries and
    contracts are grounded.

## What the map covers

Start the map with a short metadata header recording `{target_dir}`,
`{intended_purpose}`, and both base `jj` `change_id` and `commit_id` (or `git`
commit SHA) so downstream audit runs can verify scope and freshness.

Cover each dimension below, skipping any heading that genuinely does not apply.

### Overview and layout

-   Open with a plain-English overview summarizing what the system does before
    diving into components and journeys.
-   Compare `{intended_purpose}` against what entry points, tests, live wiring,
    and docs show the code actually owns.
-   Document directory structure: package layout, binaries, libraries, tests,
    external caller footprint, and how responsibilities split across
    subdirectories.

### Architecture, data, and journeys

-   Describe architecture and abstractions: major components, layering, key
    interfaces or primitives, and why those boundaries exist.
-   Trace data structures and data flow: core types and schemas, state ownership
    and lifecycle (mutability, persistence, caching), and end-to-end
    transformations.
-   Document APIs and contracts: internal and external entry points (RPC, CLI,
    proto, or library signatures), invariants, error contracts, and caller or
    dependency constraints.
-   Trace critical end-to-end journeys from trigger through internal stages to
    outputs, side effects, and failure paths.

### Assumptions, churn, and downstream signals

-   Record explicit and implicit core assumptions around concurrency, ordering,
    scale, trust or auth, lifecycle, idempotency, and failure handling.
-   Capture churn signals: high-churn files, past workaround or revert commits,
    pending migrations, and dead flags or closed `TODO` markers.
-   Add brief factual downstream gating signals so audit skills can gate
    specialist work cleanly:
    -   Privacy, auth or ACL, PII, or agent-tooling trust seams.
    -   Hot serving, QPS, or latency-sensitive paths (plus any supplied profiles
        or benchmarks).
    -   In-tree doc and agent files (`README.md`, `docs/`, `AGENTS.md`,
        runbooks).

## Grounding and style rules

-   Separate facts from judgment: document observed mechanics, invariants, and
    factual mismatches neutrally without inserting redesign opinions, so the map
    stays reliable as a shared baseline.
-   Verify code over comments: confirm behavior in implementation bodies, tests,
    and 1-hop callers rather than trusting comments or `README.md` alone, noting
    stale docs where observed.
-   Place bulk file or symbol inventories, unverified areas, and explicit gaps
    in dedicated sections at the bottom instead of crowding the narrative or
    filling gaps by inference.
-   Format code, doc, and line links per `writing-style.md`.

## Deliverables

-   Write `<appDataDir>/brain/<conversation-id>/codebase-map.md` as a
    user-facing artifact (`UserFacing: true`), or `codebase-map-{slug}.md`
    (derived from `{target_dir}`) when a map for another directory or parent
    scope already exists in the conversation so earlier maps stay intact.
-   Share a short bottom-line summary in chat covering what the codebase
    actually does, key journeys, load-bearing assumptions, churn or liveness
    highlights, and unverified edges.
-   Print the full artifact path in chat as raw inline code (such as
    `<appDataDir>/brain/<conversation-id>/codebase-map.md`), not as a markdown
    link or bare filename.
