<bugs>

## Templates and Examples

-   Read
    `~/.config/ai/prompts/references/bug-template-and-examples.md` (when present) before drafting a bug, tracking issue, milestone, or
    structured comment.
-   Skip loading references when only checking rules.

## Above `<details>` (For Skimming Teammates and Managers)

-   **Write casually and plainly**: Write in simple, terse, plain English for a
    busy teammate who has basic team context and wants the point without
    low-level code details or background lectures.
-   **Draft outside-in (`<details>` first)**: Finalize exact public contracts,
    root-cause evidence, and prevalence inside `<details>` first, then step back
    and write above `<details>` in terms of visible caller, user, or pipeline
    behavior for a reader who never opens `<details>`.
-   **Line 1 answers the bug type's 5-second reader question**:
    -   *Task*: What visible capability ships when this closes and why does it
        matter?
    -   *Problem*: What breaks for users or builds, how severe or frequent is
        it, and why care now?
    -   *Investigation*: What concrete question are we answering and what closes
        the investigation?
    -   *Findings comment*: Direct verdict, plain-English causal step,
        environment-matched impact, and concrete next step.
    -   *Design comment*: Recommended approach, why it wins, and key accepted
        trade-off.
-   **Additive optional paragraph 2**: Add a short second paragraph only for
    facts Line 1 could not hold (expected vs. observed contrast, repro
    coordinates or screenshots, causal why, or scope bounds); drop it when Line
    1 says enough, and skip restating Line 1 across sentences, sections, or
    `<details>`.
-   **Scope above `<details>` cleanly**:
    -   Cover why the issue matters alongside the high-level behavior needed
        (for tasks) or observed symptom and impact (for problem bugs).
    -   Keep specific contracts, acceptance criteria, prevalence breakdowns, and
        diagnostic details inside `<details>`, and save implementation plans and
        guesses for Comment #2+.
-   **Plain domain roles and strict backtick restraint**:
    -   Keep strict zero-identifier prose on Project or Milestone bugs, Problem
        bugs, and non-technical or leadership comms, translating code actors
        into plain domain roles and backticking only a literal user-visible flag
        or error string humans match (`DEADLINE_EXCEEDED`).
    -   On single-commit engineering Task bugs, plain roles still come first,
        allowing at most one disambiguating public flag or contract name above
        `<details>` when plain English would stay ambiguous.
    -   Keep environments, HTTP or status numbers, and common acronyms
        unbackticked.

## Neutral, Environment-Matched Triage

Follow the 3-step neutral triage pattern without dismissive labels (*noise,
trivial, harmless, benign, safe to ignore*) or raw telemetry dumps (P50/P95/P99,
QPS, CPU%, hostnames, and second-level timestamps belong inside `<details>`):

1.  **Sentence 1 (Environment-matched impact)**: For prod bugs, alerts, or when
    asked whether prod is affected, state live traffic or user impact plainly
    (or `"No live production traffic is affected."`). For test, dev-cluster,
    VIT, `mtest`, or CI failures, skip robotic
    `"No live production traffic is affected"` filler unless asked and lead with
    actual release, qualification, or shared-cluster impact, or isolation to a
    test fixture.
2.  **Sentence 2 (Mechanism, trigger, and frequency)**: State why it fails, the
    trigger condition, and measured frequency in plain words.
3.  **Sentence 3 (Action, priority, and fix)**: State the concrete next step,
    priority, and recommended fix or CL.

## Links and Evidence

-   Put `http://google3/...` code links inside `<details>`; only include a
    plain-English link above `<details>` (like
    `[cyclist cost model](http://google3/path/to/file.cc)`) when a human reader
    directly needs that pointer.
-   Exclude internal AI working specs (`ai-spec.md` and legacy
    `experimental/.../design.md`) from text above `<details>` across all bugs
    and comments; include them inside `<details>` only when implementers need
    them.
-   Embed human evidence inline (screenshots like
    <screenshot-url>, coordinates, or debug URLs)
    instead of listing evidence files as standalone bullets.
-   Leave out line numbers (`;l=` or `#L`) so links survive later edits; anchor
    to `?q=symbol:<Symbol>` or `#<heading>` instead.
-   Leave b/, cl/, go/, @user, http://screen/, and raw URLs unbackticked so
    `g3mark` auto-links them.
-   Leave parent and blocking links in native Buganizer fields (`Parent`,
    `Blocks`, `Blocked By`, `Child Issues`) instead of duplicating them in the
    body.
-   Format inline parent or related bug links in prose as a Markdown link with a
    plain-English label and the b/ ID in parentheses (such as a single project
    tracking bug or distinct relationship labels for multiple bugs; see
    `bug-template-and-examples.md`).
-   Put an optional short link list right below the body (above `<details>`):
    -   A `Related:` bullet with bare b/ links only for related or blocking bugs
        not already cited inline.
    -   Bare go/ shortlinks or `[Doc Title](<url>)` bullets without extra label
        words like "Design:" or "Context:".

## Inside `<details>` (For Implementers and Deep Dives)

-   Put `<details>`, `<summary>...</summary>` (plain text only, no Markdown,
    HTML, or `&`), and `</details>` on their own lines with blank lines before
    and after each tag so `g3mark` renders Markdown inside cleanly.
-   **Pin the minimum floor, leave discovery open**:
    -   Pin observable `## Acceptance Criteria`, exact public contracts (proto
        messages or fields, flags, RPCs, public APIs, CLI schemas), untouched
        boundaries, and sibling coordination
        (`issues readonly list-children <parent_id>` before editing).
    -   Put non-obvious verification floors (golden rebuild scripts, codegen,
        custom linters, out-of-dir tests, canary gates, CL `TAG=` rules) in
        `## Invariants & Boundaries`, phrasing Blaze targets as a starting floor
        plus mandatory affected-target discovery (`test-selector`, `rdeps`).
    -   Keep private function names, local variables, regexes, closed test
        target ceilings, and routine `blaze test` or `jj fix` boilerplate out.

## Bug and Comment Types

-   **Task / leaf bug (`<cashpw_bug_template_comment_1>`)**: Single-commit
    (`one-bug-one-CL`) work item for human or AI implementers (full ticket) and
    skimming engineers or managers (above `<details>`).
    -   Above `<details>`: short plain-English summary of what ships and why it
        matters, plus optional non-repeating context.
    -   Inside `<details><summary>Agent instructions</summary>`:
        `## Acceptance Criteria` (`- [ ] ...` observable outcomes), optional
        `## Invariants & Boundaries`, and the closing TDD/scope reminder.
-   **Problem bug (`<cashpw_problem_bug_template_comment_1>`)**: Purely
    diagnostic bug (`BUG`) awaiting human triage before deciding whether or how
    to fix it.
    -   Above `<details>`: state the observed symptom, severity or frequency
        when triage-critical, and impact on Line 1 (plus optional expected vs.
        observed contrast or repro coordinates), leaving out proposed fixes,
        target surfaces, and acceptance criteria.
    -   Inside `<details><summary>Problem details and evidence</summary>`:
        include `## Root Cause` (verified mechanism or explicit unknowns),
        `## Prevalence & Scope` (frequency, affected runs, unaffected baseline),
        `## Evidence` (citations and `http://google3/...` pointers without line
        numbers), and optional `## Open Questions`.
    -   Omit `## Acceptance Criteria`, proposed fixes,
        `<summary>Agent instructions</summary>`, and design-doc headings
        (`# Technical Design`, `# Implementation Plan`,
        `# Clarification required`).
-   **Project / tracking bug (`<cashpw_tracking_bug_template_comment_1>`)**:
    Primarily for PMs, EMs, and TPMs, plus human or AI implementers.
    -   Use plain prose and lists only: no `<details>`, no heavy headings, no
        code blocks, minimal backticks, and no pointer to Status Update (keep
        risks, open decisions, and detailed dependencies in the design doc).
    -   Link only human-facing docs (Google Docs or go/ shortlinks), never
        agent-only specs (`ai-spec.md` or legacy `experimental/.../design.md`).
    -   Include the
        `<issue-tracker>/issues/<project_bug_id>/dependencies` link,
        doc links, and the milestone table (`Milestone | Estimated start |
        Estimated end | Actual start | Actual end | Notes`).
-   **Milestone bug (adapts `<cashpw_bug_template_comment_1>`)**: Primarily for
    PMs, EMs, and TPMs, plus human or AI implementers.
    -   Above `<details>`: short plain-English summary of the milestone outcome.
    -   Inside `<details><summary>Agent instructions</summary>`: high-level
        verifiable acceptance criteria, with Bugjuggler auto-close
        (`${this} has no open children -> fixed`).
-   **Investigation bug**: For human or AI implementers investigating an issue,
    plus teammates and managers tracking progress.
    -   State the question or hypothesis and repro coordinates above
        `<details>`, tuck raw logs and commands inside `<details>`, and state
        exit criteria (findings comment or follow-up tasks).
-   **Findings comment (`<cashpw_bug_template_subsequent_comments>`)**: For
    teammates, managers, and implementers checking root cause and next steps.
    -   Above `<details>`: direct verdict on Line 1, plain-English cause,
        environment-matched impact, and concrete next step without internal code
        names or raw telemetry dumps (keep code links inside `<details>` unless
        a plain link directly helps a human).
    -   Inside `<details><summary>Agent run details</summary>`: run IDs,
        ruled-out guesses, code links, and logs (4-backtick fenced if they may
        contain triple backticks).
    -   Split unrelated topics into separate `<details>` blocks or a gpaste
        link, and skip design or plan headings (`# Technical Design`,
        `# Implementation Plan`, `# Clarification required`) or
        `<summary>Design</summary>` so findings do not shadow design comments in
        Cosmos pipelines.
-   **Design / plan comment (`<cashpw_bug_template_subsequent_comments>`)**: For
    reviewers, teammates, and implementers evaluating the approach.
    -   Above `<details>`: brief, casual plain-English summary of the
        recommended approach, why it wins, and key trade-offs or next steps
        without routine unit-test boilerplate.
    -   Inside
        `<details><summary>Technical Design / Potential Solutions</summary>`:
        `# Technical Design / Potential Solutions` for interactive bug design
        comments (automated `bug_planner_design` Cosmos stars use
        `# Technical Design Document` inside
        `<details><summary>Technical Design Document</summary>`), `## Overview`,
        `## Options Considered` (plain, self-explanatory `Option N: Short Name`
        labels), and `## Recommendation / Decision`.

</bugs>
