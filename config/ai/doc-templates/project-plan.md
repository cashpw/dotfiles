# [Project Name]: Project Plan

> Keep this document to 1-2 pages. Give managers and stakeholders a bounded
> milestone timeline and a high-level map of the work, not an ordered list of
> daily tasks or CLs. Stay one to two levels above individual tasks so readers
> can track progress and schedule risk without getting lost in implementation
> details.
>
> **Buganizer Tracking & Avoiding Churn**: Track work with a three-tier
> hierarchy: one **Project Bug** (b/<project-bug-id>) → child **Milestone Bugs**
> (b/<milestone-bug-id>) → child **Task Bugs** (created by implementers and out
> of scope for this document). For cross-team projects that span separate
> Buganizer components, use a **Buganizer Hotlist** (b/hotlists/<id>) to group
> each team's project bug. **Wait until the milestones and estimates in this
> plan are approved before creating and linking the child milestone bugs**
> (leaving links as `TBD after approval` during review) to avoid unnecessary
> Buganizer churn. Delete all prompt blockquotes as you write.

-   **Author(s)**: @author
-   **Approvers**: @approver-1, @approver-2
-   **Impacted Partner Teams**: [Team names, or "None"]
-   **Status**: `DRAFT` | `IN_REVIEW` | `APPROVED` | `IN_PROGRESS` | `COMPLETED`
-   **Tracking Bug**: b/<project-bug-id> *(Link this doc in the root bug
    description so all project docs are discoverable in one place; optional:
    b/hotlists/<id> for cross-team projects)*
-   **Last Updated**: YYYY-MM-DD

## 1. Context & Capacity Assumptions

### 1.1 Objective & Scope Summary

> Briefly summarize what is being built, why it matters, and the project
> Definition of Done in 1 short paragraph, then link to the prior documents.

For full background and design details, see the
[Problem Statement](link-to-problem-statement),
[Solution Alternatives](link-to-alternatives-doc), and
[Design Document](link-to-design-doc).

### 1.2 Staffing & Effective Capacity Assumptions

> State the headcount, FTE allocation, and calendar assumptions behind your
> timeline. Never treat 1 SWE-week of focused coding as 1 calendar week on the
> wall clock. Account for these common drags on project velocity when turning
> effort estimates into calendar dates:
>
> -   **On-Call & Operational Load**: Primary and secondary on-call shifts,
>     follow-up bugs after an on-call shift, incident response, and routine
>     upkeep.
> -   **Internal Events & Planning Cycles**: Fixit weeks, summits, team
>     offsites, hackathons, Perf/promo cycles, and quarterly OKR planning.
> -   **Time Off & Freezes**: Vacations, PTO, leave, company holidays, and
>     end-of-year production freezes.
> -   **Ramp-Up & Split Focus**: Onboarding time for SWEs new to the codebase,
>     interviewing or mentoring load, and context switching when SWEs split time
>     across multiple projects.

-   **Assigned Staffing**: [e.g., 2 SWEs at ~70% effective allocation (~1.4
    effective FTE)]
-   **Known Blackout / Low-Capacity Windows**: [e.g., Org Fixit, holidays &
    production freezes, or planned PTO]

## 2. Milestone Timeline & Bounded Estimates

> **How to Structure Milestones (Feedback Loops & Standalone Value)**:
>
> -   **Keep Milestones Short for Fast Feedback (4-6 SWE-Weeks Max)**: Whether
>     you hit or miss your milestone estimates is the clearest feedback loop for
>     knowing if the project is on track. Cap each milestone at **4-6 SWE-weeks
>     of effort** so schedule drift shows up early instead of hiding inside a
>     multi-month phase.
> -   **Deliver Standalone Value at Every Milestone**: Ideally, each milestone
>     should finish something tangible that would still be useful even if the
>     project stopped right there. It is a warning sign if a milestone only
>     matters after one or more later milestones finish; rearrange the work to
>     deliver useful increments earlier whenever the architecture allows.
>
> **How to Write Bounded Range Estimates (No Single-Point Numbers)**: Never give
> a single number or a single date for a milestone. Single numbers hide
> uncertainty and quickly turn into perceived hard commitments. Express every
> effort estimate and calendar window as a confidence range:
>
> -   **`P50` (Likely / 50% Confidence)**: The effort and finish date if work
>     goes as expected with only routine friction. Use `P50` for internal team
>     pacing.
> -   **`P90` (High-Confidence / 90% Confidence)**: The realistic upper bound
>     that absorbs foreseeable unknowns, review rounds, integration bugs, and
>     minor interrupts. **Managers and partner teams should anchor external
>     roadmaps and commitments to the `P90` bound.** A wide gap between `P50`
>     and `P90` (such as `2w` vs. `5w`) flags high technical uncertainty or
>     external coupling that needs de-risking.
>
> **Common Estimation Foot-Guns to Factor Into Your `P50`-`P90` Ranges**:
>
> -   **Review & Approval Latency**: Waiting on readability reviews, cross-team
>     `OWNERS` reviews, Security/Privacy/Launch approvals, or API and schema
>     sign-offs.
> -   **Infrastructure & Quota Lead Times**: Provisioning Spanner/Colossus
>     storage, hardware resources, or downstream QPS quotas.
> -   **Rollout, Soak & Migration Time**: Staged binary pushes (`dev` ->
>     `staging` -> `autopush` -> `prod`), two-step schema migrations, large data
>     backfills, canary soak time, and dark-launch parity checks.
> -   **The "90% Done" Trap ("Launched" Is Not "Done")**: A project is not done
>     when code submits or when the feature first rolls out to prod. It is only
>     done when documentation, the retrospective, team sharings, and filing
>     post-soak cleanup bugs (to delete rollout flags and dead code after soak)
>     are finished. Schedule this closeout work as an explicit milestone so it
>     does not get dropped when SWEs move to the next priority.
> -   **False Parallelism (Brooks's Law)**: Assuming two SWEs can finish a
>     4-SWE-week milestone in 2 calendar weeks when the tasks sit on a single
>     sequential critical path.

### 2.1 Milestone Summary Table

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

Milestone (Link Bug After Approval) | Owner(s) | Dependencies | Effort Range (`P50`-`P90` SWE-Weeks) | Target Calendar Window (`P50`-`P90`) | Verifiable Exit Criterion & Standalone Value
:---------------------------------- | :------- | :----------- | :----------------------------------- | :----------------------------------- | :-------------------------------------------
**M1: [Core Foundation]** *(Bug: TBD after approval)* | @owner | `None` | <Xw - Yw> | <Start Date - End Date> | <What tangible, useful capability is complete and verified>
**M2: [Feature Integration]** *(Bug: TBD after approval)* | @owner | `M1` | <Xw - Yw> | <Start Date - End Date> | <What tangible capability or metric proves M2 is done>
**M3: [Parallel Workstream]** *(Bug: TBD after approval)* | @owner | `M1` *(parallel with M2)* | <Xw - Yw> | <Start Date - End Date> | <What tangible capability proves M3 is done>
**M4: [Rollout, Docs & Closeout]** *(Bug: TBD after approval)* | @owner | `M2, M3` | <Xw - Yw> | <Start Date - End Date> | <100% prod ramp, docs & retro complete, and post-soak flag/code cleanup bugs filed>
**Total Project Bounds** | All | *Critical Path: M1 -> M2 -> M4* | **<Total SWE-Weeks: Xw - Yw>** | **<Final Window: Date - Date>** | <Project Definition of Done & closeout complete>

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

### 2.2 Critical Path & Sequencing

> Briefly state in plain prose which milestones sit on the sequential critical
> path and which can run in parallel, calling out where a slip in an early
> milestone directly shifts the final finish date. Omit diagrams by default; ask
> the reader first with a 1-sentence reason only if a diagram materially
> clarifies complex multi-stream dependencies.

## 3. Milestone Breakdowns

> Keep each breakdown one to two levels above individual tasks or CLs (exit
> criteria and standalone value are already captured in Table 2.1). Group the
> work into 2-4 major workstreams so readers can see *what* is being built and
> *why* the estimate range is narrow or wide.

### 3.1 M1: [Core Foundation] *(Bug: TBD after approval)*

-   **High-Level Workstreams & Deliverables**:
    -   **[Workstream 1, e.g., Storage Schema & Dual-Write Adapter]**
        (`P50: <Xw> / P90: <Yw>`): [1-2 sentences on the deliverable scope
        without listing individual CLs.]
    -   **[Workstream 2, e.g., Upstream RPC Handler & Validation]**
        (`P50: <Xw> / P90: <Yw>`): [1-2 sentences on the deliverable scope.]
-   **Uncertainty & `P50`-`P90` Range Drivers**: [Key unknowns driving the gap
    between `P50` and `P90` (such as legacy data quality, cross-team reviews, or
    on-call overlap).]

### 3.2 M2: [Feature Integration] *(Bug: TBD after approval)*

-   **High-Level Workstreams & Deliverables**:
    -   **[Workstream 1]** (`P50: <Xw> / P90: <Yw>`): [Deliverable scope.]
    -   **[Workstream 2]** (`P50: <Xw> / P90: <Yw>`): [Deliverable scope.]
-   **Uncertainty & `P50`-`P90` Range Drivers**: [Why the range is narrow or
    wide, and which assumptions carry the most schedule risk.]

### 3.3 M3: [Parallel Workstream] *(Bug: TBD after approval)*

-   **High-Level Workstreams & Deliverables**:
    -   **[Workstream 1]** (`P50: <Xw> / P90: <Yw>`): [Deliverable scope.]
-   **Uncertainty & `P50`-`P90` Range Drivers**: [Why the range is narrow or
    wide.]

### 3.4 M4: [Rollout, Docs & Closeout] *(Bug: TBD after approval)*

-   **High-Level Workstreams & Deliverables**:
    -   **[Staged Prod Rollout & Verification]** (`P50: <Xw> / P90: <Yw>`):
        [Ramping flags across `dev` -> `staging` -> `prod` and verifying target
        metrics.]
    -   **[Must-Have Docs, Retro & Cleanup Bugs]** (`P50: <Xw> / P90: <Yw>`):
        [Finishing Design Document Section 6 docs, completing the project
        retrospective and team sharing, and filing tracked follow-up bugs for
        post-soak flag/dead-code removal.]
    -   **[Optional Polish After Launch]** (`P50: <Xw> / P90: <Yw>`): [Optional
        follow-up improvements listed in Section 4.2 that can be cut or deferred
        if needed.]
-   **Uncertainty & `P50`-`P90` Range Drivers**: [e.g., Release freezes,
    backfill duration, or prod tail-latency tuning during ramp.]

## 4. External Dependencies, Schedule Risks & De-Scoping Levers

### 4.1 External & Partner Dependencies

> List every dependency outside the immediate team's control (partner team work,
> quota approvals, security reviews, or upstream migrations), the milestone it
> blocks, the need-by date, and the fallback if it slips. Delete this subsection
> if the project has no external dependencies.

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

Dependency / Partner Team | Blocks Milestone | Need-By Date | Status & Tracking Link | Fallback / Mitigation if Delayed
:------------------------ | :--------------- | :----------- | :--------------------- | :-------------------------------
<e.g., Partner Team X RPC endpoint> | `M2` | YYYY-MM-DD | b/<bug-id> (`Committed` / `At Risk`) | <e.g., Stub interface with mock replay until partner endpoint lands>
<e.g., Spanner QPS quota approval> | `M4` | YYYY-MM-DD | b/<bug-id> | <e.g., Cap initial rollout at 10% traffic in single cell>

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

### 4.2 Schedule Risks & Pre-Agreed De-Scoping Levers

> Define upfront which **nice-to-have** features (from Design Document Section
> 1.3) or non-essential post-launch items can be cut first if unexpected
> complexity or interrupts push work past the `P90` bound.

-   **Primary Schedule Risks**: [Top 1-2 events most likely to push the project
    past its `P90` bound (e.g., unexpected legacy data issues during M2
    backfill).]
-   **De-Scoping Lever 1 (First Cut to Protect `P90` Date)**: [Which
    nice-to-have feature, optimization, or secondary workflow can be cut or
    deferred without breaking the core Definition of Done from the Problem
    Statement (as updated by the Design Document), and how many SWE-weeks it
    saves.]
-   **De-Scoping Lever 2 (Minimum Viable Scope)**: [Smallest useful launch and
    closeout scope if staffing drops or a critical dependency slips.]
