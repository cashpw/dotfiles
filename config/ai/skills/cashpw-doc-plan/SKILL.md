---
name: cashpw-doc-plan
description: >-
  Collaborates with the user step by step to draft a milestone-level Project
  Plan with P50-P90 bounded estimates following
  ~/.config/ai/doc-templates/project-plan.md. Use when drafting a bounded
  milestone plan section by section. Don't use for doc reviews
  (cashpw-doc-review) or prose editing (cashpw-edit).
---

# Project plan drafting

Collaborate with the Human Lead section by section to draft a 1-2 page Project
Plan that gives managers, stakeholders, and implementers a bounded milestone
timeline (4-6 SWE-week milestones delivering standalone value), a workstream
breakdown, and pre-agreed de-scoping levers.

## Template and guides

Read the canonical template at `~/.config/ai/doc-templates/project-plan.md`,
`~/.config/ai/prompts/writing/non-technical.md`, and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting content.

-   Keep the template's metadata header and exact sections
    (`## 1. Context & Capacity Assumptions`,
    `## 2. Milestone Timeline & Bounded Estimates`,
    `## 3. Milestone Breakdowns`,
    `## 4. External Dependencies, Schedule Risks & De-Scoping Levers`) as the
    document structure.
-   Apply all estimation rules in the template's `>` blockquotes (4-6 SWE-week
    milestone cap, standalone value per milestone, P50-P90 ranges, closeout
    milestone scoping, and waiting until plan approval to create child milestone
    issues), and omit the `>` blockquotes from the drafted output.

## Subagent research

-   Deploy focused parallel subagents (staying within the 10-process concurrency
    cap) using `TypeName: "self"` and `Model: "inherit"` with a descriptive
    `Role` such as `"Reader"` or `"Critic"` to inspect the Design Document and
    target packages, assess code complexity and review or migration bottlenecks,
    and verify external dependencies or quota requirements.
-   Skip third-party subagent personas (`architect`, `reviewer`, `planner`)
    because their sandboxes lack `write_file` access to `scratch/`.

## Collaboration rules

-   Work in a tight iterative loop, presenting proposed milestone slicing, range
    estimates, and section drafts to the Human Lead for review before moving on.
-   Draft the Project Plan sequentially, section by section (Metadata & Section
    1, Section 2, Section 3, Section 4).
-   Wait for explicit Human Lead approval before writing to or modifying the
    target Markdown file or creating milestone or task tickets in the issue
    tracker.
-   Ask the Human Lead for capacity and calendar inputs upfront instead of
    guessing staffing allocations, PTO or freeze windows, or external partner
    dates.

## Constraints

### Workstream altitude and presentation

-   Follow `~/.config/ai/prompts/writing/non-technical.md` and
    `~/.config/ai/prompts/writing/docs.md` so workstreams stay plain-English and
    free of internal code-symbol dumps.
-   Keep breakdowns 1-2 levels above individual tasks or pull requests (2-4
    workstreams per milestone).
-   Leave milestone issue links as `*(Bug: TBD after approval)*` during drafting
    to avoid issue-tracker churn before estimates are approved.
-   Explain critical paths and parallel workstreams in plain prose and omit
    diagrams by default:
    -   Ask the Human Lead first with a brief reason only when a diagram
        materially clarifies complex dependencies.

### Estimates, closeout, and consistency

-   Express every workstream, milestone effort, and calendar window as a P50
    (likely) to P90 (high-confidence) range instead of single-point estimates,
    accounting for on-call load, review latency, quota lead times, and staged
    rollout soak.
-   Include a dedicated closeout milestone covering 100% production ramp, Design
    Document Section 6 documentation, the project retrospective, and tracked
    follow-up issues for post-soak flag or dead-code deletion.
-   Keep milestone IDs (`M1`, `M2`, ...) and effort or calendar bounds identical
    across Section 2.1 (Milestone Summary Table), Section 3 (Milestone
    Breakdowns), and Section 4.1 (External & Partner Dependencies).

## Execution steps

1.  Acknowledge these instructions and read
    `~/.config/ai/doc-templates/project-plan.md`,
    `~/.config/ai/prompts/writing/non-technical.md`, and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without writing or
    editing any target files yet.
2.  Ask the Human Lead for any missing initial context (skip asking for items
    already provided inline):
    -   Paths or links to the Design Document and Problem Statement.
    -   Target output file path and root tracking issue.
    -   Assigned SWE headcount, allocation, and known calendar blackouts or
        freezes.
    -   Specific questions to guide initial subagent research.
3.  Deploy parallel `Reader` subagents (`TypeName: "self"`, `Model: "inherit"`)
    once context arrives to analyze the Design Document's components, rollout
    mechanics, and dependencies, and propose a candidate milestone sequence
    (`M1`..`Mn`) for alignment before drafting.
4.  Draft Metadata and Section 1 (Context & Capacity Assumptions) internally,
    dispatch `TypeName: "self"` (`Role: "Critic"`, `Model: "inherit"`) subagents
    to critique it against `project-plan.md`, `writing/non-technical.md`, and
    `writing/docs.md`, and present the draft and critiques for review.
5.  Iterate until approved, then repeat the draft, critique, present, and
    iterate cycle for Section 2 (Milestone Timeline & Bounded Estimates),
    Section 3 (Milestone Breakdowns), and Section 4 (External Dependencies,
    Schedule Risks & De-Scoping Levers).
6.  Run `cashpw-edit` (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/non-technical.md` and
    `~/.config/ai/prompts/writing/docs.md` before committing a complete draft.
7.  Write to the target Markdown file only when the Human Lead explicitly
    authorizes committing a section or the full document.
