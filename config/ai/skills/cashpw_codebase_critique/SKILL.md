---
name: cashpw-codebase-critique
description: >-
  Critiques a codebase directory against its intended purpose and system map
  using cashpw-lead. Use when auditing architecture, abstractions, coupling,
  concurrency, security/privacy, or hot-path performance with directional fixes.
  Don't use for mapping, doc/test/cleanup audits, commit/doc reviews, or editing
  code.
---

# Codebase critique

Evaluate how well a codebase serves its `{intended_purpose}` based on a verified
system map, trace second-order problems back to upstream causes, and deliver
`<appDataDir>/brain/<conversation-id>/codebase-critique.md`.

## Step 1: ground in the system map

Check any existing or user-supplied map before prompting or critiquing so
analysis builds on verified facts instead of piecemeal reads.

### Map discovery and freshness

-   Read any user-supplied map path first, or check
    `<appDataDir>/brain/<conversation-id>/codebase-map.md` and
    `codebase-map-{slug}.md`, to extract `{target_dir}`, `{intended_purpose}`,
    and the recorded `commit_id` (or `git` commit SHA) from its metadata header.
-   Ask one brief question before starting only when `{intended_purpose}` is
    missing from both the prompt and map header, or when both `{target_dir}` and
    a map path are missing.
-   Verify freshness against both `{target_dir}` and the current `commit_id` (or
    `git` commit SHA), refreshing stale sections or regenerating the map when
    edits occurred inside the same mutable `jj` change or targets differ.

### Initialization and handoff

-   Initialize `scratch/goal.md` and `scratch/state.md` per `cashpw-lead`
    (recording `Active Skill / Plan: cashpw-codebase-critique`) when reusing a
    verified map.
-   Run the codebase map skill (`cashpw-codebase-map`,
    `~/.config/ai/skills/cashpw_codebase_map/SKILL.md`) at the coordinator level
    when no valid map exists yet, update `scratch/goal.md` and
    `scratch/state.md` for critique, and proceed to Step 2 without a separate
    chat summary covering only the map.

## Step 2: orchestrate critique via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation / Critique mode at
the coordinator level, making zero repo or external edits. Resolve `{skill_dir}`
to the directory containing the `SKILL.md` you loaded, and pass concrete
absolute paths under `{skill_dir}/references/...` to spawned subagents.

Keep Wave-1 fan-out capped at 6 total `Critic`s by separating generalist
critique from specialists gated on the map so no critic carries irrelevant
checklists.

### Subagent execution

-   Dispatch flat `TypeName: "self"` `Critic` subagents (`Model: "inherit"`,
    leaf mode) writing two-tier reports to `scratch/w{wave}-{phase}-{slug}.md`.
-   Pass `--ignore-working-copy` on parallel `jj` reads to prevent
    `.jj/working_copy/` lock stalls.
-   Search the live working tree (for example: `rg`, `jj diff`, or `git diff`)
    when auditing uncommitted changes so local edits show up.

### Generalist critics (1-2)

-   Pass `scratch/goal.md`, `scratch/state.md`, the verified map, and
    `{skill_dir}/references/critique-rubric.md`
    ([Critique Rubric](references/critique-rubric.md)).
-   Use 1 generalist on small single-package targets, or 2 on larger trees
    (splitting architecture, proportionality, and state ownership from core
    assumptions, data flow, end-to-end journeys, and churn).
-   Omit specialist lenses so generalists stay focused on cross-cutting
    structural flaws, and stay silent on clean areas.

### Specialist critics (0-3, one per activated lens)

-   Keep every lens off by default, spawning 1 dedicated specialist `Critic`
    only when `codebase-map.md` (or supplied evidence such as profiles) proves
    concrete signals from the table below.
-   Pass `scratch/goal.md`, `scratch/state.md`, the verified map,
    `{skill_dir}/references/critique-rubric.md` (for stakes calibration and
    verifying why existing boundaries exist before proposing removal, known as
    Chesterton's Fence), and the single assigned lens file.
-   Stay strictly within the assigned lens's ownership and emit `"None"` when
    clean.

Specialist lens                                                                  | Activate when map shows                                                               | Focus
:------------------------------------------------------------------------------- | :------------------------------------------------------------------------------------ | :----
[Abstraction and API lens](references/abstraction-and-api-lens.md)               | Libraries, frameworks, shared internal APIs, or public `.proto` and header surfaces   | Cold-read public schemas and headers before server code
[Data and distributed systems lens](references/data-and-distributed-lens.md)     | Storage, caches, RPCs, queues, concurrency, locking, telemetry, or stateful workflows | Isolation, overload, cancellation, telemetry, error contracts
[Performance and efficiency lens](references/performance-and-efficiency-lens.md) | Hot serving or pipeline paths, fan-out latency, memory pressure, or supplied profiles | Hot-path cliffs, lock stalls, fan-out, profile-verified vs. static tags

## Step 3: synthesize, red-team fixes, and deliver

Consolidate generalist and specialist outputs (directly or via a `Synthesizer`
subagent) into deduplicated root-cause clusters ranked by leverage and blast
radius.

### Synthesis and artifact structure

-   Red-team top candidate fixes before finalizing recommendations by checking
    repo-wide caller counts, persisted or external wire-schema constraints, and
    module ownership boundaries so directional fixes survive real deployment
    constraints.
-   Open `codebase-critique.md` (`UserFacing: true`) with a metadata header
    recording `{target_dir}`, `{intended_purpose}`, audited `commit_id` (or
    `git` commit SHA), map path used, and which specialist lenses ran or stayed
    off:
    -   Use `codebase-critique-{slug}.md` when an earlier critique already
        exists in the conversation.
-   Open with an executive summary stating overall fit against
    `{intended_purpose}`, proportionality to verified stakes (noting any
    essential core or seam to preserve), and top upstream flaws.
-   Group findings into the fewest high-impact root-cause clusters (or zero when
    clean), merging specialist findings into shared upstream causes rather than
    adding separate buckets per lens:
    -   Record the upstream cause (assumption, abstraction, data model, flow,
        trust seam, or contract), concrete second-order faults linked per
        `writing-style.md`, and 1-2 structural directional fixes with
        trade-offs.

### Triage routing

End with a triage routing table classifying each top finding into one bucket:

-   `Quick Kill`: low blast radius, clear 1-commit fix (issue tracker or direct
    patch).
-   `Redesign`: a boundary shift, a collapsed layer, or a data-model change
    (`cashpw-doc-problem` or `cashpw-doc-alternatives`).
-   `Quarantine`: high blast radius, low churn (document the invariant and skip
    refactoring).

### Silence, handoffs, and delivery

-   Report `"None"` for clean activated lenses and well-placed essential
    complexity, skipping style nits instead of padding.
-   Place lower-priority items, bulk inventories, notes on inactive lenses, and
    unverified edges in dedicated bottom sections.
-   Hand off agent-context gaps or stale docs to the codebase documentation
    audit skill (`cashpw-codebase-docs`,
    `~/.config/ai/skills/cashpw_codebase_docs/SKILL.md`) instead of drafting
    `AGENTS.md` inline, and route non-trivial dead-code, stale-flag, or
    migration deletion sweeps to the codebase cleanup audit skill
    (`cashpw-codebase-cleanup`,
    `~/.config/ai/skills/cashpw_codebase_cleanup/SKILL.md`) instead of issuing
    deletion advice directly from critique.
-   Report concisely in chat: highlight the bottom-line assessment, top upstream
    flaws, and directional fixes, printing full artifact paths as raw inline
    code rather than markdown links or bare filenames.
