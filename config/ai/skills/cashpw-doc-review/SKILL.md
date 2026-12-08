---
name: cashpw-doc-review
description: >-
  Reviews project documents (Problem Statement, Solution Alternatives, Design
  Document, Project Plan, Retrospective, or AI Working Spec) against templates
  in ~/.config/ai/doc-templates/, checking raw sources, proportionality, and
  design touchpoints. Use when critiquing a project doc or AI working spec for
  clarity, soundness, and stage readiness. Don't use for code reviews or
  drafting docs from scratch.
---

# Project document review

Perform an independent, critical review of a project document from three
engineering perspectives to verify clarity, raw-source accuracy, proportionality
and reuse, soundness, and stage readiness against its canonical template. Report
nothing (zero findings) on any perspective or check that passes cleanly instead
of inventing filler nits.

## Workflow

1.  Ask the Human Lead for the path or content of the document to review (skip
    if already provided inline).
2.  Match the document to its template under `~/.config/ai/doc-templates/`
    (`problem-statement.md`, `alternatives.md`, `design.md`, `project-plan.md`,
    `retrospective.md`, or `ai-spec.md`) and read it via `read_file` alongside
    `~/.config/ai/prompts/writing_style.md` and the matching audience guide:
    -   Human docs: `~/.config/ai/prompts/writing/docs.md`
    -   `project-plan.md`, `retrospective.md`, or leadership approvers:
        `~/.config/ai/prompts/writing/non-technical.md`
    -   `ai-spec.md`: `~/.config/ai/prompts/writing/for-agents.md`
3.  Dispatch a separate subagent (`TypeName: "self"`, `Role: "Critic"`,
    `Model: "inherit"`) for each of the three review perspectives below,
    skipping third-party personas (`architect`, `reviewer`, `planner`) because
    they lack `write_file` access to `scratch/`:
    -   Run all three perspectives inline without spawning subagents when
        running in leaf mode (or when `<subagent_reminder>` is present).
    -   Pass each subagent the path to the document under review and the full
        paths resolved in Step 2.
    -   Instruct each subagent to inspect live raw sources (implementation code,
        schemas, configs, tests) rather than trusting docstrings, comments, or
        document claims alone, write detailed findings and only high-impact
        questions to `<appDataDir>/brain/<conversation-id>/scratch/`, and write
        `None` when a perspective has no real defects.
4.  Consolidate, deduplicate, and prioritize findings (severity, category,
    target section, issue, and concrete recommendation) plus high-impact open
    questions across all three perspectives, omitting clean sections (report
    zero findings when all three perspectives are clean), either directly or
    through a `TypeName: "self"` (`Role: "Synthesizer"`, `Model: "inherit"`)
    subagent.
5.  Present the consolidated review to the Human Lead following active style
    guidelines:
    -   Recommend `cashpw-edit` (`~/.config/ai/skills/cashpw-edit/SKILL.md`)
        after content gaps close only for complete human docs with recurring
        prose issues (skip on `ai-spec.md`).

## Review perspectives

### 1. Comprehension, accuracy, repetition, and plain language

Check whether a cold engineer or stakeholder can trust and follow the document
from its text and links alone.

#### Raw-source fact-checking

-   Verify concrete technical claims (for example: call paths, defaults, schema
    bounds, existing helper behavior, rollout flags, metrics) against raw
    implementation sources rather than comments, docstrings, or author summaries
    alone.
-   Flag stale links, renamed symbols, or unverified claims missing an explicit
    `[UNVERIFIED: ...]` or `[NEEDS HUMAN INPUT: ...]` tag.

#### Plain English, repetition, and list structure

-   Flag heavy jargon, invented shorthand, wordy multi-clause sentences, filler
    words (for example: "essentially", "simply"), and mechanical AI phrasing per
    `writing_style.md`.
-   Audit qualitatively for cross-section repetition (restated rationale,
    repeated caveats, or duplicated tables); state each fact once with a forward
    or back reference.
-   Flag walls of bullets with bold labels, multi-part bullets that hide
    trailing requirements, and inline enumerations that belong in plain lists.
-   Run a 60-second check reading the upfront summary cold to confirm skipping
    inline code names leaves the plain causal chain intact.

#### Audience altitude and self-contained context

-   Verify human docs (`problem-statement`, `alternatives`, `design`,
    `project-plan`, `retrospective`) use plain roles before code names, keep
    backticks off ordinary nouns and out of prose chains, and contain zero links
    to internal `ai-spec.md` working specs (allowed only under a bottom
    `## For agents` heading in a project hub `README.md`).
-   Verify `ai-spec.md` pins concrete public contracts per
    `writing/for-agents.md` and separates verified state from assumptions.
-   Confirm the opening summary stands on its own without forcing readers
    through prior documents, linking repo paths and supporting docs instead of
    re-explaining standard infrastructure.

### 2. Heilmeier soundness, proportionality, and reuse

Audit for underspecification, faulty assumptions, over-engineering, missed
reuse, and unaddressed risks suited to the document's lifecycle stage:

1.  What problem is solved, and where is the verified baseline evidence?
2.  How does the system work today, and what are the hard constraints (SLOs,
    QPS, quotas, privacy)?
3.  Why does the chosen direction win over alternatives (including Status Quo /
    Do Nothing), and what trade-offs or steady-state costs does it accept?
4.  What are the failure modes, second-order operational effects, rollback
    hazards, or schedule risks?
5.  How will success be measured and verified in production?

Apply a proportionality and reuse-first check alongside those five questions:

-   Calibrate scrutiny to real callers, scale, irreversibility, and recovery
    cost; concentrate rigor at one-way or trust seams and keep low-stakes glue
    simple.
-   Sketch a brief greenfield baseline sized to real stakes and challenge
    proposals where glue layers, indirection, or ceremony outweigh the problem.
-   Flag speculative features, unrequested flags or runtime tuning knobs,
    strawman alternatives, and empty or superficial reuse entries.
-   Flag both premature unification (caller-specific flag forks across divergent
    callers) and overdue unification (duplicating shared logic that evolves
    together).

### 3. Template alignment and stage-specific readiness

Compare the document against `~/.config/ai/doc-templates/<template>.md` and
judge readiness for downstream consumers. Confirm multi-change human docs carry
`Project Hub: [README.md](README.md)` (or live as sibling tabs under a rich-text
`Overview` tab with `ai-spec.md` in a separate doc).

#### Problem statement (`problem-statement.md`)

-   Verify the document stays around one page, avoids prescribing premature
    technical solutions, quantifies the cost of inaction, and links a verified
    query or dashboard for `baseline X` (or notes Milestone 1 adds it).

#### Solution alternatives (`alternatives.md`)

-   Verify rejected alternatives appear at full strength (including a minimalist
    or extend-existing option and Status Quo when relevant), steady-state
    resource cost and P50-P90 effort ranges are evaluated, and low-level
    questions stay deferred to the Design Document.

#### Human design document (`design.md`)

-   Verify Page 1 (`## 1. Proposal & Decision`): 3-5 sentences of background,
    plain unbolded labels (`Objective:`, `Decision:`, `Non-goals:`), a
    qualitative objective free of solution mechanisms, a concrete mechanism in
    plain roles before code, a compact 2-3 option table (or 1-paragraph summary
    linking `alternatives.md`), and plausible non-goals with reasons.
-   Verify `## 2. Architecture` cleanly separates static contracts (`2.1`),
    end-to-end runtime flow and mutation/side-effect boundaries including
    fast-path or early-return skips (`2.2`), and existing code reused,
    consolidated, or deleted (`2.3`), keeping exhaustive file manifests and
    build wiring in an appendix or `ai-spec.md`.
-   Verify `## 3. Open Decisions & Accepted Trade-Offs` covers only one-way open
    decisions alongside candid downsides and blunt v1 deferrals.
-   Verify `## 4. Test Strategy & Local Fluency Precedents` separates
    build-time, control-plane, and runtime floors, covers flag-branch parity
    when gated, splits verbatim refactors from behavior changes, and links 1-2
    local fluent test exemplars.
-   Run an independent `T1`-`T8` touchpoint audit against the proposed change
    (do not rely on the draft's own scope claims):
    -   Raise a `P0` or `P1` stage-readiness blocker for any silently omitted
        triggered touchpoint (including `T8` local package instructions, repo
        docs, or recent rollbacks) or any unverified skip adjective (for
        example: `"negligible"`, `"minimal"`, `"trivial"`).
    -   Confirm deferred triggered measurements carry
        `[UNVERIFIED: measure via <command> before <milestone>]`.
    -   Confirm `## 5` is deleted when no `###` subsections populate it, zero
        `"N/A"` placeholders remain, and the removable Touchpoint Trigger Matrix
        block is stripped.

#### Project plan (`project-plan.md`)

-   Verify milestones stay capped at 4-6 SWE-weeks with standalone value and
    P50-P90 effort and calendar bounds.
-   Confirm staffing accounts for operational drag, a dedicated closeout
    milestone exists (covering invalidated docs from Design Document Section 5
    when triggered), and pre-agreed de-scoping levers stay clear.

#### Retrospective (`retrospective.md`)

-   Verify actual production metrics are graded against approved goals,
    divergences between design and shipped code (with reasons) are recorded,
    planned P50-P90 milestones are compared against reality, and remaining
    follow-up tasks have owners and tracking issues.

#### AI working spec (`ai-spec.md`)

-   Verify the explicit Audience banner is present and citations stay one-way
    (may link human docs; never linked from them, except under `## For agents`
    in the project hub `README.md`).
-   Verify all core sections and execution locks per `writing/for-agents.md`:
    -   80/20 scope split plus settled decisions and rejected alternatives
        (`1.1`).
    -   Starting target manifest paired with a reuse and consolidation manifest
        (`2.1`).
    -   Pinned public contracts, compact per-milestone internal data shapes and
        ownership seams, and build visibility rules (`3`).
    -   Invariants, untouched boundaries, and rollout, flag, and diff-test rules
        (`4`).
    -   Non-obvious verification floors with affected-test discovery and 1-2
        local fluent test exemplars (`5`), plus `Observed / Inferred / Unknown`
        state (`6`).
    -   Omits private helper recipes and closed test target lists.
