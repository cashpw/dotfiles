---
name: cashpw-doc-review
description: >-
  Reviews project documents (Problem Statement, Solution Alternatives, Design
  Document, Project Plan, Retrospective, or AI Working Spec) against templates
  in ~/.config/ai/doc-templates/. Use when critiquing a
  project doc or AI working spec for clarity, soundness, and stage readiness.
  Don't use for code CL reviews (use cashpw-commit-review) or drafting docs from
  scratch.
---

<system_role>

Perform an independent, critical review of a project document from three
engineering perspectives to ensure clarity, completeness, sound reasoning, and
alignment with its canonical template.

</system_role>

<instructions>

1.  Ask the Human Lead for the path (or content) of the document to review.
2.  Identify which template in `~/.config/ai/doc-templates/` matches the
    document (`problem-statement.md`, `alternatives.md`, `design.md`,
    `project-plan.md`, `retrospective.md`, or `ai-spec.md`), and read that
    template plus the matching audience guide
    (`~/.config/ai/prompts/writing/docs.md` for human docs,
    `~/.config/ai/prompts/writing/non-technical.md` for `project-plan.md` or
    manager approvers, or `~/.config/ai/prompts/writing/for-agents.md` for
    `ai-spec.md`) using `read_file` so you know the exact expectations and `>`
    prompt criteria for each section.
3.  Dispatch a separate sub-agent (`TypeName: "self"`, `Role: "Critic"`,
    `Model: "inherit"`) to critique the document from each of the three
    perspectives in `<perspectives>` below (never use third-party sub-agent
    personas like `architect`, `reviewer`, `codesigner`, or `planner`, which
    lack `write_file` access to `scratch/`):
    -   Provide each sub-agent with the Principal Systems Engineer reviewer
        role, the path to the document under review, the path to the matching
        template in `~/.config/ai/doc-templates/`, and the matching
        `writing/*.md` guide.
    -   Each sub-agent must save its detailed critiques, notes, and 0 to 3
        high-impact questions for the author to a scratch file in
        `<appDataDir>/brain/<conversation-id>/scratch/`.
4.  Dispatch a synthesis sub-agent (`TypeName: "self"`, `Role: "Synthesizer"`,
    `Model: "inherit"`) or synthesize directly to consolidate, de-duplicate, and
    prioritize the critiques (with severity, category, target section, issue,
    and concrete recommendation) and open questions for the author across all
    three perspectives.
5.  Present your consolidated findings, critiques, and questions to the Human
    Lead, formatted according to the active user and workspace style guidelines.

</instructions>

<perspectives>

<perspective>

### 1. Comprehension, Simplicity & Plain Language

Can an engineer or stakeholder outside the immediate author's head fully
understand the document based *only* on its text and linked references? Audit
specifically for:

-   **Simple, Terse Plain English**:
    -   Flag pompous jargon, wordy multi-clause sentences, filler words (e.g.,
        "essentially", "simply"), and synonym redundancies.
    -   Ensure every sentence earns its place.
-   **Audience Altitude & Backtick Discipline**:
    -   For human docs (`problem-statement`, `alternatives`, `design`,
        `project-plan`, `retrospective`), verify plain roles before code names
        (`writing/docs.md` or `writing/non-technical.md`), restrained backtick
        usage (no backticks on ordinary nouns or backtick chains in prose), and
        zero links to internal `ai-spec.md` working specs.
    -   For `ai-spec.md`, verify concrete public contracts
        (`writing/for-agents.md`) and explicit separation of verified state from
        assumptions.
-   **Self-Contained Context**: Verify that the upfront summary gives a reader
    enough context without forcing them to read the entire chain of prior
    documents, while linking to supporting docs and google3 paths rather than
    re-explaining standard infrastructure.
-   **Unstated Team Context**: Flag ambiguous domain terms, undefined edge
    cases, or unstated system assumptions.

</perspective>

<perspective>

### 2. Heilmeier Catechism, Soundness & Risk Audit

Audit the document for underspecification, faulty assumptions, missing evidence,
and unaddressed risks relevant to its lifecycle stage:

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

*If any question appropriate to this document's stage is unaddressed or
unanswerable from the text, flag it as a gap.*

</perspective>

<perspective>

### 3. Template Alignment & Stage-Specific Readiness

Compare the document directly against the section prompts in its matching
`~/.config/ai/doc-templates/<template>.md` file and evaluate
whether the document is ready for its downstream consumers:

-   **If reviewing a Problem Statement (`problem-statement.md`)**: Does it stay
    within ~1 page, avoid prescribing premature technical solutions, quantify
    the cost of inaction, and link to a verified query/dashboard for baseline X
    (or note that Milestone 1 must establish it)?
-   **If reviewing Solution Alternatives (`alternatives.md`)**: Does it present
    the strongest version of rejected alternatives, evaluate steady-state
    resource/quota cost and P50-P90 effort ranges, and isolate deferred
    low-level questions for the Design Document?
-   **If reviewing a Human Design Document (`design.md`)**:
    -   Does Section 1 + `2.1 Overview` distill the solution-free Objective, the
        2 to 3 load-bearing architectural tensions, and component boundaries in
        plain prose (so the causal chain holds even if a reader skips code
        names) without dumping inline file manifests, `BUILD` wiring, or
        agent-spec execution blueprints?
    -   Are key public contracts, proto and storage schemas, error handling,
        observability, rollout/rollback safety, and documentation deliverables
        clear?
    -   Does it propose and defend candidly (plausible Non-Goals with reasons,
        realistic alternatives with dealbreakers, explicit downsides, and
        second-order effects)?
    -   Were irrelevant `"N/A"` sections trimmed, and are there zero links to
        internal `ai-spec.md` working specs?
-   **If reviewing a Project Plan (`project-plan.md`)**:
    -   Are milestones capped at 4-6 SWE-weeks with standalone value and P50-P90
        effort/calendar bounds?
    -   Do staffing assumptions account for operational drag?
    -   Does a dedicated closeout milestone exist, and are pre-agreed de-scoping
        cut-lines defined?
-   **If reviewing a Retrospective (`retrospective.md`)**: Does it evaluate
    actual production metrics against the approved goals, clearly record where
    and why the shipped code diverged from the Design Document, compare planned
    P50-P90 milestones against reality, and assign owners/bugs (b/<id>) to all
    remaining follow-up work?
-   **If reviewing an AI Working Spec (`ai-spec.md`)**:
    -   Does it carry the explicit internal AI-spec Audience banner and strictly
        one-way citations (may link human docs; never linked from them)?
    -   Does it follow `writing/for-agents.md`: pinned public contracts and
        `BUILD` visibility, concurrency/trust/rollback invariants, non-obvious
        verification floors paired with affected-target discovery
        (`test-selector` / `rdeps`), `Observed vs. Inferred/Unknown` table, and
        an 80/20 deferred scope list, while omitting private helper recipes and
        closed Blaze target lists?

</perspective>

</perspectives>
