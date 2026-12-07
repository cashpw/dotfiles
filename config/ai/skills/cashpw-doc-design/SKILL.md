---
name: cashpw-doc-design
description: >-
  Collaborates with the user step by step to draft a self-contained
  Senior/Staff-grade Design Document following
  ~/.config/ai/doc-templates/design.md. Use when authoring a human design doc
  section by section. Don't use for AI working specs (ai-spec.md), doc reviews
  (cashpw-doc-review), or prose editing (cashpw-edit).
---

# Design document drafting

Collaborate with the Human Lead section by section to draft a Senior/Staff-grade
Design Document ("propose and defend") so a cold engineer or Tech Lead can
evaluate architectural soundness, component ownership, trade-offs, failure
modes, and operational or rollback safety. Keep internal AI working specs in a
separate `ai-spec.md`, never here.

## Template and guides

Read the canonical template at `~/.config/ai/doc-templates/design.md` and
`~/.config/ai/prompts/writing/docs.md` via `read_file` before asking questions
or drafting content.

-   Keep the template's metadata header and top-level sections (`## 1. Context`,
    `## 2. Proposed Solution`, `## 3. Alternative Solutions`, `## 4. Testing`,
    `## 5. Rollout & Rollback`, `## 6. Documentation`, `## 7. Project Plan`) as
    the canonical outline.
-   Trim, delete, or merge the template's `####` sub-headings to fit the change,
    leaving zero `"N/A"` placeholders.
-   Follow the `>` blockquotes to guide each kept section, and delete them from
    the drafted output.

## Subagent research

-   Deploy focused parallel subagents (staying within the 10-process concurrency
    cap) using `TypeName: "self"` and `Model: "inherit"` with a descriptive
    `Role` such as `"Reader"` or `"Critic"` for codebase research, tracing
    callers and boundaries, verifying public schema or API contracts, and
    stress-testing architectural failure modes.
-   Skip third-party subagent personas (`architect`, `reviewer`, `planner`)
    because their sandboxes lack `write_file` access to `scratch/`.

## Collaboration rules

-   Work in a tight iterative loop, presenting proposed drafts and changes to
    the Human Lead for review before moving on.
-   Draft sequentially, section by section, splitting `## 2. Proposed Solution`
    into 2.1 Overview, 2.2 Details, 2.3 Observability & Quality Attributes, and
    2.4 Second-Order Effects, Technical Debt & Caveats:
    -   Note topics for later sections briefly when they arise during earlier
        discussion.
-   Wait for explicit Human Lead approval before writing to or modifying the
    target Markdown file.
-   Stop and ask clarifying questions instead of guessing whenever subjective
    design choices, missing context, or under-specified requirements appear.

## Constraints

### Distillation and plain roles first

-   Follow `~/.config/ai/prompts/writing/docs.md` to lead with plain roles,
    boundaries, and failure modes.
-   Backtick only copy-paste tokens, pairwise disambiguation, or 1-2 primary
    public boundary anchors, keeping prose free of backtick chains.
-   Lead key sections with plain unbolded anchor labels (for example:
    `Problem:`, `Objective:`, `Decision:`) so skimming readers can jump straight
    to a topic.

### Overview altitude and AI working specs

-   Distill Section 1 and 2.1 Overview (up to 1 page) around a qualitative
    Objective free of solution mechanisms and the 2-3 load-bearing architectural
    tensions (ownership, trust and failure boundaries, compatibility, and
    rollback safety) in plain prose.
-   Summarize concrete changes (and how rules or components stay updated over
    time) in 2.1 Overview, and place trade-offs in Local Design Trade-Offs or
    Alternative Solutions.
-   Include minimal boundary contract snippets only after plain prose is clear
    and only where the contract proves a boundary decision.
-   Move exhaustive manifests of modified files, secondary structs, build-target
    visibility wiring, and agent-execution steps out of human prose into a
    linked appendix or a separate `ai-spec.md`.
-   Keep citations one-way: never link `ai-spec.md` back from this Design
    Document.

### Candor and presentation

-   Present only alternatives a smart engineer would advocate for (plus Status
    Quo), stating real upsides alongside dealbreakers.
-   Admit downsides of the chosen design, and document second-order effects plus
    retired vs. incurred technical debt with tracking issue links.
-   Omit Mermaid, DOT, and ASCII diagrams by default:
    -   Ask the Human Lead first with a brief explanation of what it would show
        only when a diagram materially clarifies complex boundaries or state
        flow.
-   Link directly to repository paths, existing documentation, and prior
    documents (Problem Statement and Solution Alternatives) instead of
    re-explaining standard infrastructure or libraries.

### Section hygiene and verification

-   Propose upfront which `####` sub-headings from `design.md` to keep, merge,
    or drop.
-   Keep a 1-line confirmation under `#### Security & Privacy` ("No PII or user
    data stored; no data-deletion changes required.") even when auth or PII
    changes do not apply.
-   Insert `[NEEDS HUMAN INPUT: ...]` and ask the Human Lead whenever subagent
    research cannot verify an interface or behavior.

## Execution steps

1.  Acknowledge these instructions and read
    `~/.config/ai/doc-templates/design.md` and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without writing or
    editing any target files yet.
2.  Ask the Human Lead for any missing initial context (skip asking for items
    already provided inline):
    -   Paths or links to the Problem Statement and Solution Alternatives.
    -   Target output file path and root tracking issue.
    -   Specific technical questions to guide initial subagent research.
3.  Deploy parallel `Reader` subagents (`TypeName: "self"`, `Model: "inherit"`)
    once context arrives to inspect relevant packages, callers, and boundary
    contracts, then synthesize findings to propose a tailored outline of which
    `####` sub-headings to include.
4.  Draft Metadata and Section 1 (Context) internally, dispatch
    `TypeName: "self"` (`Role: "Critic"`, `Model: "inherit"`) subagents to
    critique it against `design.md` and `writing/docs.md` (checking that plain
    roles carry the causal chain and prose stays free of backtick chains), and
    present the draft and critiques for review.
5.  Iterate until the current section is approved, then advance section by
    section through Sections 2 (2.1 through 2.4), 3, 4, 5, 6, and 7.
6.  Run `cashpw-edit` (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/docs.md` before committing a complete
    human-facing draft (skip on `ai-spec.md`).
7.  Write to the target Markdown file only when the Human Lead explicitly
    authorizes committing a section or the full document.
