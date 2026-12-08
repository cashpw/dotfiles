# [Project Name]: Retrospective

> Keep this document to 1-2 pages. Like the other documents in this series, each
> doc reflects what was true at the time it was written. Rather than going back
> and rewriting the Design Document or Project Plan after the project finishes,
> use this retrospective to record what actually happened: whether we solved the
> original problem, how the code diverged from the design, how our timeline
> estimates held up, and what was left unfinished. Because readers rarely click
> through a chain of prior documents, make this doc self-contained and delete
> all prompt blockquotes as you write.
>
> **Tip: Let an LLM Draft This via Issue-Mining**: For long-running projects
> where it is hard to remember what happened months ago, paste the prompt below
> into an agent with issue-tracker access to generate a first draft from your
> issue tree:
>
> ```text
> Read the root Project Issue (<issue-id>), along with the linked Problem
> Statement, Solution Alternatives, Design Document, and Project Plan.
> 1. Fetch child Milestone Issues and their child Task Issues in the issue
>    tracker (including any linked cross-team tracking list). Prioritize
>    Milestone Issue summary comments, design-change notes, and rollbacks rather
>    than reading every routine task change.
> 2. Reconstruct the calendar window for each milestone from when work began
>    (first active change or status update, since Milestone Issues are often
>    created together at plan approval) to when the milestone finished (or
>    today's date for the Closeout milestone). Do not equate elapsed calendar
>    weeks with actual SWE-weeks of effort; factor in the staffing and blackout
>    assumptions from the Project Plan or leave [NEEDS HUMAN INPUT: ...]
>    placeholders for actual SWE-weeks.
> 3. From the issue comments and key change descriptions, identify:
>    - Where the shipped implementation diverged from the Design Document while
>      still solving the underlying problem.
>    - What caused schedule delays, rework, or unexpected friction.
>    - Which milestone or task issues are still open or were closed as Obsolete
>      / Won't Fix.
> 4. List any still-open child issues so I can mark them Obsolete or move them
>    to a backlog.
> 5. Using these findings, write a first draft of the Retrospective following
>    ~/.config/ai/doc-templates/retrospective.md (leaving
>    [NEEDS HUMAN INPUT: ...] placeholders in Section 1.2 if production
>    dashboard metrics are not recorded in the issues).
> ```

-   **Author(s)**: @author
-   **Reviewers**: @reviewer-1, @reviewer-2
-   **Impacted Partner Teams**: [Team names, or "None"]
-   **Status**: `DRAFT` | `IN_REVIEW` | `COMPLETED`
-   **Project Hub**: [README.md](README.md) *(omit if standalone; link all
    active project docs from the hub)*
-   **Tracking Issue**: `<issue-id>` *(Link this doc in the root issue
    description so all project docs are discoverable in one place; include any
    cross-team tracking list link)*
-   **Last Updated**: YYYY-MM-DD

## 1. Summary & Results

### 1.1 Problem & What We Shipped

> Briefly summarize the original problem, what we built to fix it, and the
> headline outcome in 1 short paragraph, then link to the earlier documents.

For earlier context, see the [Problem Statement](link-to-problem-statement),
[Solution Alternatives](link-to-alternatives-doc),
[Design Document](link-to-design-doc), and [Project Plan](link-to-project-plan).

### 1.2 Did We Solve the Problem?

> Evaluate each goal, target metric, and hard constraint (SLOs, QPS, quotas)
> from the Problem Statement (as updated by the approved Design Document)
> against actual production results.

-   **[Goal / Metric 1]** (`Met` | `Partial` | `Missed`)
    -   **Target**: [Approved baseline and target.]
    -   **Actual Result**: [What happened in production, with links to
        dashboards, queries, or verifying bugs.]
    -   **Details & Caveats**: [Why the metric moved (or did not), edge cases
        uncovered in prod, or remaining gaps.]
-   **[Goal / Constraint / SLO 2]** (`Met` | `Partial` | `Missed`)
    -   **Target**: [Required SLO, quota limit, or capability milestone.]
    -   **Actual Result**: [Measured prod behavior and evidence links.]
    -   **Details & Caveats**: [Context on production stability, caller
        ergonomics, or trade-offs made.]

## 2. Design vs. What We Actually Built

> Explain where and why the shipped implementation diverged from the Design
> Document while still solving the underlying problem, and confirm that
> permanent codebase docs reflect what is actually running in prod.

-   **[Component / Area 1, e.g., Storage Schema or RPC Interface]**
    -   **Original Design**: [What the Design Document specified.]
    -   **What We Built Instead & Why**: [How the final code differs (with links
        to relevant task issues or changes), why we changed course, and how it
        still solves the problem.]
-   **Permanent Documentation Updates**: [Confirm that `README.md`,
    `ARCHITECTURE.md`, `AGENTS.md`, and on-call runbooks were updated to match
    the shipped code, or link to the follow-up bug in Section 4.3.]

## 3. Timeline, Estimates & Bug Cleanup

### 3.1 Planned vs. Actual Milestones

> Compare the P50-P90 ranges from the Project Plan against actual execution
> (using the retrospective completion date as the end date for the Closeout
> milestone), and note what drove any major differences.

<!-- mdformat off(reason: standard GFM table rendering) -->
Milestone Issue | Planned Effort (P50-P90) | Planned Window (P50-P90) | Actual Window (Start - Close) | Actual Effort & Why It Differed
:-------------- | :------------------------- | :----------------------- | :---------------------------- | :------------------------------
**[M1: Core Foundation](<tracking-issue-url>)** | <Xw - Yw> | <Start Date - End Date> | <Start Date - End Date> | <Actual SWE-weeks & why it landed near P50 or differed>
**[M2: Feature Integration](<tracking-issue-url>)** | <Xw - Yw> | <Start Date - End Date> | <Start Date - End Date> | <Actual SWE-weeks & what drove any slip or speedup>
**[M3: Closeout](<tracking-issue-url>)** | <Xw - Yw> | <Start Date - End Date> | <Start Date - End Date> | <Actual SWE-weeks through retro completion>
**Total Project** | **<Total Xw - Yw>** | **<Planned Window>** | **<Actual Window>** | <Summary of overall staffing & velocity vs. plan>
<!-- mdformat on -->

### 3.2 Incomplete Work & Issue Hygiene

> Before marking the root Project Issue `Done` or `Fixed`, **clean up the issue
> tree**: close dropped milestone or task issues as `Obsolete` (`Won't Fix`)
> with a link to this retro, or move still-needed issues out to a team backlog
> (and list active post-closeout tasks in Section 4.3). Explain below what was
> cut or deferred and why it was safe to stop here.

-   **Cut or Deferred Scope**: [Which milestones, secondary workflows, or
    de-scoping levers were dropped or paused, with links to the obsoleted or
    backlog issues (`<issue-id>`).]
-   **Why We Stopped Here & Remaining Risk**: [Why the project was marked done
    without this work (e.g., diminishing returns, priority shift, or deadline)
    and any caveats left behind.]

## 4. Lessons & Follow-Ups

### 4.1 What Went Well

> List 1-3 concrete practices, tools, or workflows worth repeating on the next
> project (for example, an early prototype that caught a bad schema, or
> milestone slicing that let us ship early value).

### 4.2 What Slowed Us Down

> List 1-3 bottlenecks that hurt velocity (such as cross-team review latency,
> quota lead times, bad capacity assumptions, or missing test tooling) and state
> how you will adjust P50-P90 estimates on future Project Plans as a result.

### 4.3 Remaining Follow-Up Bugs

> Assign an owner and a live ticket to every remaining post-closeout task (such
> as deleting rollout flags after a 30-day soak or paying down intentional
> shortcuts). Delete this subsection if zero follow-up work remains.

<!-- mdformat off(reason: standard GFM table rendering) -->
Follow-Up Task / Tech Debt | Owner | Tracking Issue | Target Date / Trigger
:------------------------- | :---- | :------------- | :--------------------
<e.g., Remove rollout flag `--enable_foo` and legacy `v1` handler> | @owner | `<issue-id>` | <e.g., After 30-day prod soak (YYYY-MM-DD)>
<e.g., Update team runbook / `AGENTS.md` with new schema rules> | @owner | `<issue-id>` | <YYYY-MM-DD>
<!-- mdformat on -->
