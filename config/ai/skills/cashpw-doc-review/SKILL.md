---
name: cashpw-doc-review
description: >-
  Reviews project documents (Problem Statement, Solution Alternatives, Design
  Document, Project Plan, Retrospective, or AI Working Spec) against templates
  in ~/.config/ai/doc-templates/. Use when critiquing a
  project doc or AI working spec for clarity, soundness, and stage readiness.
  Don't use for code reviews or drafting docs from scratch.
---

# Project document review

Perform an independent, critical review of a project document from three
engineering perspectives to verify clarity, completeness, sound reasoning, and
alignment with its canonical template.

## Workflow

1.  Ask the Human Lead for the path or content of the document to review (skip
    asking if already provided inline).
2.  Match the document to its template under `~/.config/ai/doc-templates/`
    (`problem-statement.md`, `alternatives.md`, `design.md`, `project-plan.md`,
    `retrospective.md`, or `ai-spec.md`) and read it via `read_file` alongside
    `~/.config/ai/prompts/writing_style.md` and the matching audience guide
    (loading the exact `>` prompt criteria for each section):
    -   Human docs: `~/.config/ai/prompts/writing/docs.md`
    -   `project-plan.md`, `retrospective.md`, or leadership approvers:
        `~/.config/ai/prompts/writing/non-technical.md`
    -   `ai-spec.md`: `~/.config/ai/prompts/writing/for-agents.md`
3.  Dispatch a separate subagent (`TypeName: "self"`, `Role: "Critic"`,
    `Model: "inherit"`) for each of the three review perspectives below,
    skipping third-party subagent personas (`architect`, `reviewer`, `planner`)
    because they lack `write_file` access to `scratch/`:
    -   Run all three review perspectives inline without spawning subagents when
        running in leaf mode (or when `<subagent_reminder>` is present).
    -   Give each subagent the Principal Systems Engineer reviewer role, the
        path to the document under review, and the full paths resolved in Step 2
        (matching template in `~/.config/ai/doc-templates/`,
        `~/.config/ai/prompts/writing_style.md`, and matching audience guide).
    -   Have each subagent write its detailed critiques, notes, and only
        high-impact author questions (omitting minor ones) to a scratch file in
        `<appDataDir>/brain/<conversation-id>/scratch/`.
4.  Consolidate, deduplicate, and prioritize critiques (with severity, category,
    target section, issue, and concrete recommendation) and open questions
    across all three perspectives, either directly or through a
    `TypeName: "self"` (`Role: "Synthesizer"`, `Model: "inherit"`) subagent.
5.  Present consolidated findings, critiques, and questions to the Human Lead
    following the active user and workspace style guidelines:
    -   Recommend running `cashpw-edit`
        (`~/.config/ai/skills/cashpw-edit/SKILL.md`) after content gaps are
        resolved for complete human-facing docs with recurring prose issues
        (never on `ai-spec.md`).

## Review perspectives

### 1. Comprehension, simplicity, and plain language

Check whether an engineer or stakeholder outside the author's head can
understand the document from its text and linked references alone.

#### Plain English and list structure

-   Flag pompous jargon, invented shorthand, wordy multi-clause sentences,
    filler words (for example: "essentially", "simply"), and mechanical AI
    phrasing patterns per `writing_style.md`.
-   Flag walls of bullets with bold labels, multi-part "and" bullets, and inline
    colon or `First/Second/Third` enumerations that belong in plain lists.
-   Run a 60-second check reading each overview cold to confirm that skipping
    inline code names leaves the plain causal chain intact.
-   Verify every sentence earns its place.

#### Audience altitude and backtick discipline

-   Verify human docs (`problem-statement`, `alternatives`, `design`,
    `project-plan`, `retrospective`) use plain roles before code names per
    `writing/docs.md` or `writing/non-technical.md`, keep backticks off ordinary
    nouns and out of prose chains, and contain zero links to internal
    `ai-spec.md` working specs.
-   Verify `ai-spec.md` pins concrete public contracts per
    `writing/for-agents.md` and separates verified state from assumptions.

#### Self-contained context

-   Confirm the upfront summary gives enough context without forcing readers
    through prior documents, linking directly to supporting docs and repository
    paths instead of re-explaining standard infrastructure.
-   Flag ambiguous domain terms, undefined edge cases, or unstated team
    assumptions.

### 2. Heilmeier catechism, soundness, and risk audit

Audit the document for underspecification, faulty assumptions, missing evidence,
and unaddressed risks appropriate to its lifecycle stage, flagging any
unanswered question suited to that stage as a gap:

1.  What problem are you trying to solve, and where is the verified baseline
    evidence?
2.  How does the system work today, and what are the hard constraints (SLOs,
    QPS, quotas, privacy)?
3.  Why does the chosen direction win over alternatives (including Status Quo /
    Do Nothing), and what trade-offs or steady-state resource costs does it
    accept?
4.  What are the failure modes, second-order operational effects, rollback
    hazards, or schedule risks?
5.  How will success be measured and verified in production?

### 3. Template alignment and stage-specific readiness

Compare the document against the section prompts in its matching
`~/.config/ai/doc-templates/<template>.md` file and judge readiness for
downstream consumers.

#### Problem statement (`problem-statement.md`)

-   Verify the document stays within ~1 page, avoids prescribing premature
    technical solutions, quantifies the cost of inaction, and links to a
    verified query or dashboard for `baseline X` (or notes that Milestone 1 must
    establish it).

#### Solution alternatives (`alternatives.md`)

-   Verify the document presents the strongest version of rejected alternatives,
    evaluates steady-state resource or quota cost and P50-P90 effort ranges, and
    isolates deferred low-level questions for the Design Document.

#### Human design document (`design.md`)

-   Verify Section 1 and Section 2.1 (Overview):
    -   Lead with plain unbolded anchor labels (for example: `Problem:`,
        `Objective:`, `Decision:`) and keep the Objective in Section 1.1
        (Problem & Objective Summary) qualitative and mechanism-free.
    -   Summarize concrete changes (and how rules or components update over
        time) in Section 2.1 (Overview).
    -   Distill the 2-3 load-bearing architectural tensions and component
        boundaries in plain prose without inline file manifests, build-target
        wiring, or agent-spec blueprints.
-   Verify key public contracts, schema and storage designs, error handling,
    observability, build-time vs. control-plane vs. runtime verification layers,
    rollout and rollback safety, and documentation deliverables are clear.
-   Verify candid trade-off analysis (plausible Non-Goals with reasons,
    realistic alternatives with dealbreakers, explicit downsides, and
    second-order effects).
-   Confirm irrelevant `"N/A"` sections were trimmed and zero links point to
    internal `ai-spec.md` working specs.

#### Project plan (`project-plan.md`)

-   Verify milestones stay capped at 4-6 SWE-weeks with standalone value and
    P50-P90 effort and calendar bounds.
-   Confirm staffing assumptions account for operational drag, a dedicated
    closeout milestone exists, and scope cut lines agreed in advance are
    defined.

#### Retrospective (`retrospective.md`)

-   Verify the document evaluates actual production metrics against approved
    goals, records where and why shipped code diverged from the Design Document,
    compares planned P50-P90 milestones against reality, and assigns owners and
    tracking issues to all remaining follow-up work.

#### AI working spec (`ai-spec.md`)

-   Verify the document carries the explicit internal AI-spec Audience banner
    and keeps citations strictly one-way (may link human docs; never linked from
    them).
-   Verify compliance with `writing/for-agents.md`:
    -   Pins public contracts, build visibility, and concurrency, trust, and
        rollback invariants.
    -   Pairs non-obvious verification floors with affected-test discovery, an
        `Observed vs. Inferred/Unknown` table, and an 80/20 deferred scope list.
    -   Omits private helper recipes and closed test target lists.
