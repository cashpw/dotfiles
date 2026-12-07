---
name: cashpw-doc-alternatives
description: >-
  Collaborates with the user step by step to evaluate high-level architectural
  approaches and draft a Solution Alternatives document following
  ~/.config/ai/doc-templates/alternatives.md. Use when comparing candidate
  technical directions before a detailed design. Don't use for detailed design
  docs (cashpw-doc-design), doc reviews (cashpw-doc-review), or prose editing
  (cashpw-edit).
---

# Solution alternatives drafting

Collaborate with the Human Lead section by section to draft a 1-2 page Solution
Alternatives document that aligns stakeholders on a high-level technical
direction before writing a detailed Design Document.

## Template and guides

Read the canonical template at `~/.config/ai/doc-templates/alternatives.md` and
`~/.config/ai/prompts/writing/docs.md` (plus
`~/.config/ai/prompts/writing/non-technical.md` when approvers include PMs, EMs,
or TPMs) via `read_file` before asking questions or drafting content.

-   Keep the template's metadata header and exact section headings
    (`## 1. Context & Requirements`, `## 2. Comparison`,
    `## 3. Recommended Solution`, `## 4. Rejected Alternatives`,
    `## 5. Shared Findings & Deferred Scope`) as the document structure.
-   Follow the template's `>` blockquotes as section instructions and evaluation
    criteria, and omit them from the drafted output.

## Subagent research

-   Deploy focused parallel subagents (staying within the 10-process concurrency
    cap) using `TypeName: "self"` and `Model: "inherit"` with a descriptive
    `Role` such as `"Reader"` or `"Critic"` to explore candidate system
    boundaries in the codebase, check partner team interfaces, estimate
    steady-state resource footprints, and run or inspect prototype spikes.
-   Skip third-party subagent personas (`architect`, `reviewer`, `planner`)
    because their sandboxes lack `write_file` access to `scratch/`.

## Collaboration rules

-   Work in a tight iterative loop, presenting proposed section drafts and
    trade-off tables to the Human Lead for review before moving on.
-   Draft sequentially, one top-level section at a time (Metadata & Section 1,
    Section 2, Section 3, Section 4, Section 5), noting deferred low-level
    questions in Section 5.2 as they come up.
-   Wait for explicit Human Lead approval before writing to or modifying the
    target Markdown file.
-   Stop and ask clarifying questions whenever candidate options, evaluation
    priorities, or effort bounds are ambiguous rather than guessing.

## Constraints

### Scope and presentation

-   Keep the document to 1-2 pages focused on component boundaries, data flow,
    cross-team coupling, steady-state resource and quota cost, and P50-P90
    effort ranges, following `writing/docs.md` (and `writing/non-technical.md`
    for leadership approvers).
-   Defer exact schema field names and retry parameters to Section 5.2
    (Questions Deferred to the Design Document).
-   Present approaches in plain prose and leave diagrams out by default:
    -   Ask the Human Lead first with a brief reason only when a diagram
        materially clarifies complex boundaries.

### Candor, estimates, and verification

-   Present the strongest version of each rejected alternative at the same level
    of detail as the recommended solution, including Status Quo / Do Nothing (or
    a non-engineering workaround) when relevant, and state the exact dealbreaker
    that ruled each option out.
-   Express every effort figure in the Section 2 comparison table as a P50-P90
    range (for example: 3w-5w) and never use single-point effort numbers.
-   Insert `[NEEDS HUMAN INPUT: ...]` and ask the Human Lead whenever subagent
    research cannot verify a system capability or quota limit.

## Execution steps

1.  Acknowledge these instructions and read
    `~/.config/ai/doc-templates/alternatives.md` and
    `~/.config/ai/prompts/writing/docs.md` (plus
    `~/.config/ai/prompts/writing/non-technical.md` for leadership approvers)
    via `read_file` without writing or editing any target files yet.
2.  Ask the Human Lead for any missing initial context (skip asking for items
    already provided inline):
    -   Link or path to the Problem Statement.
    -   Target output file path and root tracking issue.
    -   Candidate approaches in mind.
    -   Specific technical questions to guide subagent research.
3.  Deploy parallel `Reader` subagents (`TypeName: "self"`, `Model: "inherit"`)
    once context arrives to investigate the codebase and candidate
    architectures, then synthesize findings and confirm which options to compare
    before drafting.
4.  Draft the Metadata Header and Section 1 (Context & Requirements) internally,
    dispatch `TypeName: "self"` (`Role: "Critic"`, `Model: "inherit"`) subagents
    to critique it against the template prompts and `writing/docs.md` (plus
    `writing/non-technical.md` for leadership approvers), and present the draft
    and critiques for review.
5.  Iterate until the current section is approved, then repeat the draft,
    critique, present, and iterate cycle through Sections 2, 3, 4, and 5.
6.  Run `cashpw-edit` (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/docs.md` (plus
    `~/.config/ai/prompts/writing/non-technical.md` for leadership approvers)
    before committing a complete draft.
7.  Write to the target Markdown file only when the Human Lead explicitly
    authorizes committing a section or the full document.
