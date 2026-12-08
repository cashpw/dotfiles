# [Project name]: Retrospective

> Keep this document concise and self-contained. Like the other documents in
> this series, each doc reflects what was true when it was written. Rather than
> rewriting the Design document or Project plan after the project finishes, use
> this retrospective to record what actually happened: whether we solved the
> original problem, how the code diverged from the design, how our timeline
> estimates held up, and what was left unfinished. Delete all prompt blockquotes
> as you write.
>
> Tip (let an LLM draft this via issue-mining): for long-running projects where
> it is hard to remember what happened months ago, paste the prompt below into
> an agent with issue-tracker access to generate a first draft from your issue
> tree:
>
> ```text
> Read the root Project issue (`<issue-id>`), along with the linked Problem
> statement, Solution alternatives, Design document, and Project plan.
> 1. Fetch child Milestone issues and their child Task issues in the issue
>    tracker (including any linked cross-team tracking list). Prioritize
>    Milestone issue summary comments, design-change notes, and rollbacks rather
>    than reading every routine task change.
> 2. Reconstruct the calendar window for each milestone from when work began
>    (first active change or status update, since Milestone issues are often
>    created together at plan approval) to when the milestone finished (or
>    today's date for the Closeout milestone). Do not equate elapsed calendar
>    weeks with actual SWE-weeks of effort; factor in the staffing and blackout
>    assumptions from the Project plan or leave [NEEDS HUMAN INPUT: ...]
>    placeholders for actual SWE-weeks.
> 3. From the issue comments and key change descriptions, identify:
>    - Where the shipped implementation diverged from the Design document while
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

-   Author(s): @author
-   Reviewers: @reviewer-1, @reviewer-2
-   Impacted partner teams: [Team names, or "None"]
-   Status: `draft` | `review` | `current` | `needs update` | `obsolete`
-   Project hub: [README.md](README.md) *(omit if standalone; link all active
    project docs from the hub)*
-   Tracking issue: `<issue-id>` *(link this doc in the root issue description
    so all project docs are discoverable in one place; include any cross-team
    tracking list link)*
-   Last updated: YYYY-MM-DD

## 1. Summary and results

### 1.1. Problem and what we shipped

> Summarize the original problem, what we built to fix it, and the headline
> outcome in a short paragraph, then link to the earlier documents.

For earlier context, see the [Problem statement](link-to-problem-statement),
[Solution alternatives](link-to-alternatives-doc),
[Design document](link-to-design-doc), and [Project plan](link-to-project-plan).

### 1.2. Did we solve the problem?

> Evaluate each goal, target metric, and hard constraint (SLOs, QPS, quotas)
> from the Problem statement (as updated by the approved Design document)
> against actual production results.

-   [Goal or metric 1] - `Met` | `Partial` | `Missed`
    -   Target: [Approved baseline and target.]
    -   Actual result: [What happened in production, with links to dashboards,
        queries, or verifying issues.]
    -   Details and caveats: [Why the metric moved (or did not), edge cases
        uncovered in prod, or remaining gaps.]
-   [Goal, constraint, or SLO 2] - `Met` | `Partial` | `Missed`
    -   Target: [Required SLO, quota limit, or capability milestone.]
    -   Actual result: [Measured prod behavior and evidence links.]
    -   Details and caveats: [Context on production stability, caller
        ergonomics, or trade-offs made.]

## 2. Design vs. what we actually built

> Explain where and why the shipped implementation diverged from the Design
> document while still solving the underlying problem, and confirm that
> permanent codebase docs reflect what is actually running in prod.

-   [Component or area 1, e.g., Storage schema or RPC interface]
    -   Original design: [What the Design document specified.]
    -   What we built instead and why: [How the final code differs (with links
        to relevant task issues or changes), why we changed course, and how it
        still solves the problem.]
-   Permanent documentation updates: [Confirm that `README.md`,
    `ARCHITECTURE.md`, `AGENTS.md`, and on-call runbooks match the shipped code,
    or link to the follow-up issue in Section 4.3.]

## 3. Timeline, estimates, and issue cleanup

### 3.1. Planned vs. actual milestones

> Compare the `P50`-`P90` ranges from the Project plan against actual execution
> (using the retrospective completion date as the end date for the Closeout
> milestone), and note what drove any major differences.

<!-- mdformat off(reason: standard GFM table rendering) -->

Milestone issue | Planned effort (`P50`-`P90`) | Planned window (`P50`-`P90`) | Actual window (start - close) | Actual effort and why it differed
:-------------- | :--------------------------- | :--------------------------- | :---------------------------- | :--------------------------------
[M1: Core foundation](<tracking-issue-url>) | <Xw - Yw> | <Start date - End date> | <Start date - End date> | <Actual SWE-weeks and why it landed near P50 or differed>
[M2: Feature integration](<tracking-issue-url>) | <Xw - Yw> | <Start date - End date> | <Start date - End date> | <Actual SWE-weeks and what drove any slip or speedup>
[M3: Closeout](<tracking-issue-url>) | <Xw - Yw> | <Start date - End date> | <Start date - End date> | <Actual SWE-weeks through retro completion>
Total project | <Total Xw - Yw> | <Planned window> | <Actual window> | <Summary of overall staffing and velocity vs. plan>

<!-- mdformat on -->

### 3.2. Incomplete work and issue hygiene

> Before marking the root Project issue `Done` or `Fixed`, clean up the issue
> tree: close dropped milestone or task issues as `Obsolete` (`Won't Fix`) with
> a link to this retro, or move still-needed issues out to a team backlog (and
> list active post-closeout tasks in Section 4.3). Explain below what was cut or
> deferred and why it was safe to stop here.

-   Cut or deferred scope: [Which milestones, secondary workflows, or de-scoping
    levers were dropped or paused, with links to obsoleted or backlog issues
    (`<issue-id>`).]
-   Why we stopped here and remaining risk: [Why the project closed without this
    work (for example: diminishing returns, priority shift, or deadline) and any
    caveats left behind.]

## 4. Lessons and follow-ups

### 4.1. What went well

> List concrete practices, tools, or workflows worth repeating on the next
> project (for example: an early prototype that caught a bad schema, or
> milestone slicing that shipped early value).

### 4.2. What slowed us down

> List bottlenecks that hurt velocity (such as cross-team review latency, quota
> lead times, bad capacity assumptions, or missing test tooling) and state how
> you will adjust `P50`-`P90` estimates on future Project plans as a result.

### 4.3. Remaining follow-up issues

> Assign an owner and a live ticket to every remaining post-closeout task (such
> as deleting rollout flags after a soak or paying down intentional shortcuts).
> Delete this subsection if zero follow-up work remains.

<!-- mdformat off(reason: standard GFM table rendering) -->

Follow-up task / tech debt | Owner | Tracking issue | Target date / trigger
:------------------------- | :---- | :------------- | :--------------------
<e.g., Remove rollout flag `--enable_foo` and legacy `v1` handler> | @owner | `<issue-id>` | <e.g., After prod soak (YYYY-MM-DD)>
<e.g., Update team runbook / `AGENTS.md` with new schema rules> | @owner | `<issue-id>` | <YYYY-MM-DD>

<!-- mdformat on -->
