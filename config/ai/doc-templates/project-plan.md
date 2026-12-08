# [Project name]: Project plan

> Keep this document concise and high-level. Give managers and stakeholders a
> bounded milestone timeline and a map of the work, not an ordered list of daily
> tasks or changes. Stay one to two levels above individual tasks so readers can
> track progress and schedule risk without getting lost in implementation
> details.
>
> Issue tracking and avoiding churn: track work with a three-tier hierarchy: one
> Project issue (`<issue-id>`) -> child Milestone issues
> (`<milestone-issue-id>`) -> child Task issues (created by implementers and out
> of scope for this document). For cross-team projects spanning separate
> components, group each team's project issue under a shared tracking list or
> label. Wait until the milestones and estimates in this plan are approved
> before creating and linking child milestone issues (leave links as
> `TBD after approval` during review) to avoid tracker churn. Delete all prompt
> blockquotes as you write.

-   Author(s): @author
-   Approvers: @approver-1, @approver-2
-   Impacted partner teams: [Team names, or "None"]
-   Status: `draft` | `review` | `current` | `needs update` | `obsolete`
-   Project hub: [README.md](README.md) *(omit if standalone; link all active
    project docs from the hub)*
-   Tracking issue: `<issue-id>` *(link this doc in the root issue description
    so all project docs are discoverable in one place; include any cross-team
    tracking list link)*
-   Last updated: YYYY-MM-DD

## 1. Context and capacity assumptions

### 1.1. Objective and scope summary

> Summarize what is being built, why it matters, and the project Definition of
> done in a short paragraph, then link to the prior documents.

For full background and design details, see the
[Problem statement](link-to-problem-statement),
[Solution alternatives](link-to-alternatives-doc), and
[Design document](link-to-design-doc).

### 1.2. Staffing and effective capacity assumptions

> State the headcount, FTE allocation, and calendar assumptions behind your
> timeline. Never treat 1 SWE-week of focused coding as 1 calendar week on the
> wall clock. Account for common drags on project velocity when turning effort
> estimates into calendar dates:
>
> -   On-call and operational load (primary and secondary shifts, follow-up bugs
>     after shifts, incident response, and routine upkeep).
> -   Internal events and planning cycles (summits, offsites, hackathons,
>     bug-bash or cleanup weeks, performance cycles, and quarterly OKR
>     planning).
> -   Time off and freezes (vacations, PTO, leave, holidays, and end-of-year
>     production freezes).
> -   Ramp-up and split focus (onboarding time, interviewing or mentoring load,
>     and context switching across multiple projects).

-   Assigned staffing: [e.g., 2 SWEs at ~70% effective allocation (~1.4
    effective FTE)]
-   Known blackout or low-capacity windows: [e.g., org-wide bug bash, holidays
    and production freezes, or planned PTO]

## 2. Milestone timeline and bounded estimates

> How to structure milestones (feedback loops and standalone value):
>
> -   Keep milestones short for fast feedback (4-6 SWE-weeks max) so schedule
>     drift surfaces early instead of hiding inside a multi-month phase.
> -   Deliver standalone value at every milestone so finished work stays useful
>     even if the project stops there; rearrange work whenever a milestone only
>     matters after later milestones finish.
>
> How to write bounded range estimates (no single-point numbers): single numbers
> hide uncertainty and quickly become hard commitments. Express every effort
> estimate and calendar window as a confidence range:
>
> -   `P50` (likely / 50% confidence) covers effort and finish dates under
>     routine friction for internal pacing.
> -   `P90` (high-confidence / 90% confidence) absorbs foreseeable unknowns,
>     review rounds, integration bugs, and minor interrupts; anchor external
>     roadmaps and partner commitments to `P90`. A wide `P50`-`P90` gap (such as
>     `2w` vs. `5w`) signals high uncertainty or external coupling to de-risk.
>
> Common estimation traps to factor into `P50`-`P90` ranges:
>
> -   Review and approval latency (language style or maintainer reviews,
>     cross-team code owners, security/privacy/launch approvals, and API or
>     schema sign-offs).
> -   Infrastructure and quota lead times (provisioning storage, hardware, or
>     downstream QPS quotas).
> -   Rollout, soak, and migration time (staged pushes across dev, staging,
>     canary, and prod, two-step schema migrations, large backfills, canary
>     soak, and dark-launch parity checks).
> -   The "90% done" trap: a project finishes only when docs, the retrospective,
>     team sharings, and tracked post-soak cleanup issues (deleting rollout
>     flags and dead code) are complete; schedule closeout as its own milestone.
> -   False parallelism (Brooks's law): two SWEs cannot finish a sequential
>     4-SWE-week critical path in 2 calendar weeks.

### 2.1. Milestone summary table

<!-- mdformat off(reason: standard GFM table rendering) -->

Milestone (link issue after approval) | Owner(s) | Dependencies | Effort range (`P50`-`P90` SWE-weeks) | Target calendar window (`P50`-`P90`) | Verifiable exit criterion and standalone value
:------------------------------------ | :------- | :----------- | :----------------------------------- | :----------------------------------- | :---------------------------------------------
M1: [Core foundation] *(TBD after approval)* | @owner | `None` | <Xw - Yw> | <Start date - End date> | <What tangible, useful capability is complete and verified>
M2: [Feature integration] *(TBD after approval)* | @owner | `M1` | <Xw - Yw> | <Start date - End date> | <What tangible capability or metric proves M2 is done>
M3: [Parallel workstream] *(TBD after approval)* | @owner | `M1` *(parallel with M2)* | <Xw - Yw> | <Start date - End date> | <What tangible capability proves M3 is done>
M4: [Rollout, docs, and closeout] *(TBD after approval)* | @owner | `M2, M3` | <Xw - Yw> | <Start date - End date> | <100% prod ramp, docs and retro complete, and post-soak cleanup issues filed>
Total project bounds | All | *Critical path: M1 -> M2 -> M4* | <Total SWE-weeks: Xw - Yw> | <Final window: Date - Date> | <Project Definition of done and closeout complete>

<!-- mdformat on -->

### 2.2. Critical path and sequencing

> State in plain prose which milestones sit on the sequential critical path and
> which can run in parallel, calling out where an early slip shifts the final
> finish date. Omit diagrams by default; ask the reader first with a
> single-sentence reason only if a diagram materially clarifies complex
> multi-stream dependencies.

## 3. Milestone breakdowns

> Keep each breakdown one to two levels above individual tasks or changes (exit
> criteria and standalone value already live in Table 2.1). Group each milestone
> into major workstreams so readers can see *what* is being built and *why* the
> estimate range is narrow or wide. Keep milestone IDs (`M1`, `M2`, ...) and
> `P50`-`P90` bounds consistent across Table 2.1, Section 3, and Section 4.1.

### 3.1. M1: [Core foundation] *(TBD after approval)*

Workstreams and deliverables:

-   [Workstream 1, e.g., Storage schema and dual-write adapter] -
    `P50: <Xw> / P90: <Yw>`: [1-2 sentences on the deliverable scope without
    listing individual changes.]
-   [Workstream 2, e.g., Upstream RPC handler and validation] -
    `P50: <Xw> / P90: <Yw>`: [1-2 sentences on the deliverable scope.]

Uncertainty and `P50`-`P90` range drivers: [Key unknowns driving the gap between
`P50` and `P90` (such as legacy data quality, cross-team reviews, or on-call
overlap).]

### 3.2. M2: [Feature integration] *(TBD after approval)*

Workstreams and deliverables:

-   [Workstream 1] - `P50: <Xw> / P90: <Yw>`: [Deliverable scope.]
-   [Workstream 2] - `P50: <Xw> / P90: <Yw>`: [Deliverable scope.]

Uncertainty and `P50`-`P90` range drivers: [Why the range is narrow or wide, and
which assumptions carry the most schedule risk.]

### 3.3. M3: [Parallel workstream] *(TBD after approval)*

Workstreams and deliverables:

-   [Workstream 1] - `P50: <Xw> / P90: <Yw>`: [Deliverable scope.]

Uncertainty and `P50`-`P90` range drivers: [Why the range is narrow or wide.]

### 3.4. M4: [Rollout, docs, and closeout] *(TBD after approval)*

Workstreams and deliverables:

-   [Staged prod rollout and verification] - `P50: <Xw> / P90: <Yw>`: [Ramping
    flags across dev, staging, and prod and verifying target metrics.]
-   [Required docs, retrospective, and cleanup issues] -
    `P50: <Xw> / P90: <Yw>`: [Updating any invalidated evergreen docs from the
    Design document details (when triggered), completing the project
    retrospective and team sharing, and filing tracked follow-up issues for
    post-soak flag and dead-code removal.]

Uncertainty and `P50`-`P90` range drivers: [e.g., Release freezes, backfill
duration, or prod tail-latency tuning during ramp.]

## 4. External dependencies, schedule risks, and de-scoping levers

### 4.1. External and partner dependencies

> List every dependency outside the immediate team's control (partner team work,
> quota approvals, security reviews, or upstream migrations), the milestone it
> blocks, the need-by date, and the fallback if it slips. Delete this subsection
> if the project has no external dependencies.

<!-- mdformat off(reason: standard GFM table rendering) -->

Dependency / partner team | Blocks milestone | Need-by date | Status and tracking link | Fallback / mitigation if delayed
:------------------------ | :--------------- | :----------- | :----------------------- | :-------------------------------
<e.g., Partner Team X RPC endpoint> | `M2` | YYYY-MM-DD | `<issue-id>` (`Committed` / `At risk`) | <e.g., Stub interface with mock replay until partner endpoint lands>
<e.g., Database QPS quota approval> | `M4` | YYYY-MM-DD | `<issue-id>` | <e.g., Cap initial rollout at 10% traffic in single region>

<!-- mdformat on -->

### 4.2. Schedule risks and pre-agreed de-scoping levers

> Define upfront which secondary capabilities (within the explicit scope
> boundaries of the Problem statement and Design document) can be cut or
> deferred first if unexpected complexity or interrupts push work past the `P90`
> bound.

-   Primary schedule risks: [Top events most likely to push the project past its
    `P90` bound (for example: unexpected legacy data issues during M2
    backfill).]
-   De-scoping lever 1 (first cut to protect `P90` date): [Secondary workflow,
    optimization, or non-critical deliverable that can be cut or deferred
    without breaking the core Definition of done, and the SWE-weeks saved.]
-   De-scoping lever 2 (minimum viable scope): [Smallest useful launch and
    closeout scope if staffing drops or a critical dependency slips.]
