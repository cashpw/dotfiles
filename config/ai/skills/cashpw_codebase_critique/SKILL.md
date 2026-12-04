---
name: cashpw-codebase-critique
description: >-
  Critiques a codebase directory against its intended purpose and system map
  using cashpw-lead. Use when auditing architecture, abstractions, coupling,
  concurrency, security/privacy, or hot-path performance with directional fixes.
  Don't use for mapping, doc/test/cleanup audits, CL/doc reviews, or editing
  code.
---

# Codebase Critique

Evaluate how well a codebase serves its `{intended_purpose}` based on a verified
system map, trace second-order problems back to upstream causes, and deliver
`<appDataDir>/brain/<conversation-id>/codebase-critique.md`.

## Step 1: Ground in the System Map

Check any existing or user-supplied map before prompting or critiquing so
analysis builds on verified facts instead of piecemeal reads.

-   Read any user-supplied map path first, or check
    `<appDataDir>/brain/<conversation-id>/codebase-map.md` and
    `codebase-map-{slug}.md`, to extract `{target_dir}`, `{intended_purpose}`,
    and the recorded `commit_id` (or `p4base` CL) from its metadata header.
-   Ask one brief question before starting only when `{intended_purpose}` is
    missing from both the prompt and map header, or when both `{target_dir}` and
    a map path are missing.
-   Check freshness against both `{target_dir}` and the current `commit_id` (or
    `p4base` CL), refreshing stale sections or regenerating the map when edits
    occurred inside the same mutable `jj` change or targets differ.
-   When reusing a verified map, initialize `scratch/goal.md` and
    `scratch/state.md` per `cashpw-lead` (recording
    `Active Skill / Plan: cashpw-codebase-critique`).
-   When no valid map exists yet, run the codebase map skill
    (`cashpw-codebase-map`, `~/.config/ai/skills/cashpw_codebase_map/SKILL.md`)
    at the coordinator level, update `scratch/goal.md`
    and `scratch/state.md` for critique, and proceed to Step 2 without a
    separate map-only chat summary.

## Step 2: Orchestrate Critique via cashpw-lead

Load and follow the lead orchestration skill (`cashpw-lead`,
`~/.config/ai/skills/cashpw-lead/SKILL.md`) in Consultation / Critique mode at
the coordinator level, making
zero repo or external edits. Resolve `{skill_dir}` to the directory containing
the `SKILL.md` you loaded, and pass concrete absolute paths under
`{skill_dir}/references/...` to spawned subagents.

-   Dispatch flat `TypeName: "self"` `Critic` subagents (`Model: "inherit"`,
    leaf mode) writing two-tier reports to `scratch/w{wave}-{phase}-{slug}.md`:
    -   Pass `--ignore-working-copy` on parallel `jj` reads to prevent
        `.jj/working_copy/` lock stalls.
    -   Pass `--corpus=local --local` on `cs` queries when auditing uncommitted
        CitC changes so searches reflect local edits.
-   Keep Wave-1 fan-out capped at 6 total `Critic`s by separating generalist
    critique from map-gated specialists so no critic carries irrelevant
    checklists:
    -   **Generalist `Critic`s (1 to 2)**:
        -   **Inputs**: Pass `scratch/goal.md`, `scratch/state.md`, the verified
            map, `{skill_dir}/references/critique-rubric.md`
            ([Critique Rubric](references/critique-rubric.md)), plus
            `readability` when relevant.
        -   **Sizing and domain split**: Use 1 generalist on small
            single-package targets, or 2 on larger trees (architecture,
            proportionality, and state ownership vs. core assumptions, data
            flow, end-to-end journeys, and churn).
        -   **Scope and silence**: Omit specialist lenses so generalists stay
            focused on cross-cutting structural flaws, and stay silent on clean
            areas.
    -   **Specialist `Critic`s (0 to 4, one per activated lens)**:
        -   **Gating**: Keep every lens off by default; spawn 1 dedicated
            specialist `Critic` only when `codebase-map.md` (or supplied
            evidence such as profiles) proves concrete signals from the table
            below.
        -   **Inputs**: Pass `scratch/goal.md`, `scratch/state.md`, the verified
            map, `{skill_dir}/references/critique-rubric.md` (for stakes
            calibration and Chesterton's Fence), its single assigned lens file,
            and that lens's installed Google3 skills.
        -   **Scope and silence**: Stay strictly within the assigned lens's
            ownership and emit `"None"` when clean.

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

| Specialist Lens | Activate When Map Shows | Installed Skills and Focus |
| :--- | :--- | :--- |
| [Abstraction and API Lens](references/abstraction-and-api-lens.md) | Libraries, frameworks, shared internal APIs, or public `.proto` and header surfaces | `proto-style`, `readability`; read public protos and headers cold before server code |
| [Data and Distributed Systems Lens](references/data-and-distributed-lens.md) | Storage, caches, RPCs, queues, concurrency, locking, telemetry, or multi-step stateful workflows | `evaluating-rpc-error-codes`, `proto-style`; isolation, overload, cancellation, observability |
| [Security and Privacy Lens](references/security-and-privacy-lens.md) | External or untrusted ingress, auth or RPC ACLs, user or location PII, persisted user records, or agent-tooling trust seams | `datapol-annotator`, `evaluating-rpc-error-codes`; trust boundaries, Datapol, Wipeout, CitC and shell safety |
| [Performance and Efficiency Lens](references/performance-and-efficiency-lens.md) | Hot serving or pipeline paths, fan-out latency sensitivity, memory pressure, or supplied profiles or benchmarks (off on cold CLIs) | `readability`; C++ serving cliffs, lock stalls, RPC fan-out; separate profile-verified from static cliffs |

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

## Step 3: Synthesize, Red-Team Fixes, and Deliver

Consolidate generalist and specialist outputs (directly or via a `Synthesizer`
subagent) into deduplicated root-cause clusters ranked by leverage and blast
radius.

-   **Red-team top candidate fixes**: Before finalizing recommendations, check
    global `cs` caller counts, persisted or external proto constraints, and
    `OWNERS` boundaries so directional fixes survive Google3 reality.
-   **Write a metadata header**: Open `codebase-critique.md` (or
    `codebase-critique-{slug}.md` when an earlier critique exists in the
    conversation; `UserFacing: true`) with `{target_dir}`, `{intended_purpose}`,
    audited `commit_id` (or `p4base` CL), map path used, and which specialist
    lenses ran or stayed off.
-   **Open with an executive summary**: State overall fit against
    `{intended_purpose}`, proportionality to verified stakes (noting any
    essential core or seam to preserve), and top upstream flaws.
-   **Present at most 5 to 8 root-cause clusters (or fewer when clean)**: Merge
    specialist findings into shared upstream root causes rather than adding
    separate buckets per lens.
    -   **Upstream cause**: Which assumption, abstraction, data model, flow,
        trust seam, or contract is off.
    -   **Second-order problems**: Concrete downstream faults or drag linked per
        `writing-style.md`.
    -   **Directional fixes**: 1 to 2 structural alternatives with trade-offs.
-   **End with a Triage Routing Table**: Classify each top finding as:
    -   `Quick Kill`: low blast radius, clear 1-CL fix (`cashpw-tasks` or direct
        patch).
    -   `Redesign`: boundary, layer-collapse, or data-model shift
        (`cashpw-doc-problem` or `cashpw-doc-alternatives`).
    -   `Quarantine`: high blast radius, low churn (document the invariant and
        skip refactoring).
-   **Stay silent when clean**: Report `"None"` for clean activated lenses and
    well-placed essential complexity, and skip style nits instead of padding.
-   **Separate bulk and uncertain details**: Place lower-priority items, bulk
    inventories, inactive-lens notes, and unverified edges in dedicated bottom
    sections.
-   **Hand off agent-context gaps**: When structural findings expose missing
    agent guardrails or stale docs, point the user to the codebase documentation
    audit skill (`cashpw-codebase-docs`,
    `~/.config/ai/skills/cashpw_codebase_docs/SKILL.md`) instead of drafting
    `AGENTS.md` inline.
-   **Hand off cleanup sweeps**: Route non-trivial dead-code, stale-flag, or
    migration deletion sweeps to the codebase cleanup audit skill
    (`cashpw-codebase-cleanup`,
    `~/.config/ai/skills/cashpw_codebase_cleanup/SKILL.md`) instead of issuing
    deletion advice directly from critique.
-   **Report concisely in chat**: Highlight the bottom-line assessment, top
    upstream flaws, and directional fixes, printing full artifact paths as raw
    inline code rather than markdown links or bare filenames.
