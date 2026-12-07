---
name: cashpw-doc-problem
description: >-
  Collaborates with the user step by step to draft a concise, evidence-backed
  Problem Statement following ~/.config/ai/doc-templates/problem-statement.md.
  Use when framing a problem and measurable success criteria before proposing
  solutions. Don't use for architectural options (cashpw-doc-alternatives), doc
  reviews (cashpw-doc-review), or prose editing (cashpw-edit).
---

# Problem statement drafting

Collaborate with the Human Lead section by section to draft a one-page
(~500-word) Problem Statement that aligns stakeholders on what is broken, why it
matters now, and what measurable outcome defines success.

## Template and guides

Read the canonical template at `~/.config/ai/doc-templates/problem-statement.md`
and `~/.config/ai/prompts/writing/docs.md` via `read_file` before asking
questions or drafting content.

-   Keep the template's metadata header and exact section headings
    (`## 1. Problem Summary`, `## 2. Significance`,
    `## 3. Solution Requirements`) as the document structure.
-   Follow the template's `>` blockquotes as section requirements and prompts,
    and omit them from the drafted output.

## Subagent research

-   Deploy focused parallel subagents (staying within the 10-process concurrency
    cap) using `TypeName: "self"` and `Model: "inherit"` with a descriptive
    `Role` such as `"Reader"` or `"Critic"` to inspect existing code paths,
    search issue trackers, locate postmortems, and find dashboards or metric
    queries measuring the current baseline.
-   Skip third-party subagent personas (`architect`, `reviewer`, `planner`)
    because their sandboxes lack `write_file` access to `scratch/`.

## Collaboration rules

-   Work in a tight iterative loop, presenting proposed section drafts and edits
    to the Human Lead for review before moving on.
-   Draft sequentially, one top-level section at a time (Metadata & Section 1,
    Section 2, Section 3), briefly noting items for later sections as they come
    up.
-   Wait for explicit Human Lead approval before writing to or modifying the
    target Markdown file.
-   Stop and ask clarifying questions instead of guessing whenever scope
    boundaries, baseline metrics, or constraints are unclear.

## Constraints

### Scope and prose

-   Follow `~/.config/ai/prompts/writing/docs.md` for plain roles before code
    names and plain unbolded bullets.
-   Keep the finished document to roughly one page (~500 words).
-   Describe what is broken and the required black-box outcomes without
    prescribing internal code changes or architectures (save technical options
    for the Solution Alternatives document).

### Evidence and baselines

-   Link every claim about reach, toil, or degradation to concrete evidence
    (issues, postmortems, dashboards, or code paths).
-   Verify in Section 3.1 (Definition of Done) that a query or dashboard
    measures `baseline X` today:
    -   State explicitly that Milestone 1 of the Project Plan must add
        instrumentation before locking `target Y` when `baseline X` is not yet
        measured.
-   Insert `[NEEDS HUMAN INPUT: ...]` and ask the Human Lead whenever subagent
    research cannot find a metric, quota, or SLO target.

### Root issue discoverability

-   Remind the Human Lead to link the Problem Statement in the root tracking
    issue description so all project documents stay discoverable in one place.

## Execution steps

1.  Acknowledge these instructions and read
    `~/.config/ai/doc-templates/problem-statement.md` and
    `~/.config/ai/prompts/writing/docs.md` via `read_file` without writing or
    editing any target files yet.
2.  Ask the Human Lead for any missing initial context (skip asking for items
    already provided inline):
    -   The problem area.
    -   Target output file path and root tracking issue.
    -   Specific questions to guide subagent research.
3.  Deploy parallel `Reader` subagents (`TypeName: "self"`, `Model: "inherit"`)
    once context arrives to gather evidence from the codebase, issue tracker, or
    docs, then synthesize findings before drafting.
4.  Draft the Metadata Header and Section 1 (Problem Summary) internally,
    dispatch `TypeName: "self"` (`Role: "Critic"`, `Model: "inherit"`) subagents
    to critique it against the template prompts and `writing/docs.md` (checking
    for leaked technical solutions or vague claims), and present the draft and
    critiques for review.
5.  Iterate until the current section is approved, then repeat the draft,
    critique, present, and iterate cycle for Section 2 (Significance) and
    Section 3 (Solution Requirements).
6.  Run `cashpw-edit` (`~/.config/ai/skills/cashpw-edit/SKILL.md`) with
    `~/.config/ai/prompts/writing/docs.md` before committing a complete draft.
7.  Write to the target Markdown file only when the Human Lead explicitly
    authorizes committing a section or the full document.
