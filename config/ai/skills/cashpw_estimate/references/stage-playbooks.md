# Stage Playbooks, Artifact Layout, and Worked Example

Load only the playbook matching the active stage, and pair it with the
stage-gated lookups from the grounding checklist linked from `SKILL.md`.

## Stage 1: Napkin-Math Estimate

Use for an early pitch, Problem Statement, Solution Alternatives, or rough
outline before a design doc exists.

-   **Group into big buckets**:
    -   Size around major chunks (core infra, integration, backfill, launch and
        closeout) instead of guessing CL lists.
    -   Spot big multipliers early, like net-new storage, cross-team contracts,
        long backfills, or privacy and security reviews.
-   **Size non-code work around its real waits**:
    -   For design spikes, eval calibration, doc migrations, or policy rollouts,
        size data prep, eval runs, stakeholder review, and approval SLAs instead
        of CL stages.
-   **Compare Solution Alternatives side by side**:
    -   Show P50-P90 effort and calendar dates for each option in one table.
    -   Call out where ongoing resource cost, partner coupling, or migration
        risk separates the options.
-   **Pick a spike vs. MVP gate**:
    -   Recommend a **time-boxed spike** when the goal is clear and the spread
        comes from an answerable technical question (like throughput limits or
        partner API behavior), and set a date to re-estimate for Stage 2.
    -   Recommend an **MVP or prototype first** when goals, success metrics, or
        ownership are still fuzzy, so you don't lock in fake dates.

Label Stage 1 output Provisional and name what unlocks Stage 2.

## Stage 2: Design-Stage Estimate

Use when a draft or approved Design Document lays out components, data flows,
testing, and rollout steps.

-   **Slice into deliverable milestones**:
    -   Group components into verifiable deliverables, separating core launch
        work from parallel tracks and closeout.
    -   Check package boundaries, language mix (for readability queues),
        cross-team `OWNERS`, and shared registries that force CLs to serialize.
-   **Account for review stages and non-coding floors**:
    -   Remember LLM-assisted coding is quick, so size around CL batches, review
        stages (with the 24-hour grace period), staged pushes, two-step schema
        changes, backfills, canary soak, quota lead times, and closeout work.
    -   Map known holidays, freezes, and team events across the dates.

Label Stage 2 output Provisional and list the staffing, partner, or PTO details
needed to commit at Stage 3.

## Stage 3: Pre-Implementation Estimate

Use when a task breakdown or Buganizer tree (Project Bug → Milestone Bugs → Task
Bugs) exists before coding starts.

-   **Trace the critical path**:
    -   Check `Blocks` edges in `issues` to separate the sequential critical
        path from parallel streams and closeout.
    -   Flag shared files (`BUILD`, central registries, config tables, golden
        suites) and CL batching habits that serialize parallel engineers.
-   **Verify people and queues**:
    -   Confirm each contributor's allocation (or use the 70% default), on-call
        shifts, and PTO.
    -   Check recent `critique` review speed in target directories to tune the
        1-2 day per-stage baseline, watching for multiple streams hitting the
        same external `OWNERS`.

Label Stage 3 Committed only if no critical-path assumptions are left unverified
and no prototype gate is open; otherwise keep it Provisional.

## Stage 4: Mid-Implementation Re-Estimate

Use when work is already underway and stakeholders want an updated forecast.

-   **Audit what is left**:
    -   Check remaining deliverables, open or blocked bugs, CLs sitting in
        review, scope creep, newly found coupling, and upcoming blackouts.
-   **Estimate pace when nobody logged effort**:
    -   Buganizer issues rarely have `effort` filled in, so judge pace from
        finished deliverables per calendar week adjusted for staffing and review
        or interrupt stalls.
    -   Separate one-time ramp-up delays from ongoing drags, apply the adjusted
        pace only to similar remaining work, and keep fixed soak or SLA floors
        unchanged.
-   **Show the delta clearly**:
    -   Report old vs. new remaining effort (rounded to half-weeks) and dates,
        keeping core launch and closeout separate.
    -   Name the net shift and main cause; if only prior dates exist (with no
        earlier SWE-week baseline), report the date shift without making up old
        effort numbers.
    -   If updated P90 slips past a hard deadline, call out de-scoping options
        right away.

## Artifact Structure (`estimate.md`)

Write `<appDataDir>/brain/<conversation-id>/estimate.md` with these sections
(skip any section that doesn't apply):

1.  **Header & Summary**: Project name, stage, Provisional/Committed status, and
    core launch vs. full closeout totals (half-week steps).
2.  **Capacity & Blackouts**: Staffing table (70% focus default or verified
    FTE), on-call weeks, PTO, holidays, and freezes.
3.  **Milestone Overview**: Summary table using milestone names, half-week
    effort ranges, calendar dates, and critical-path links.
4.  **Milestone & Category Breakdowns**: One subsection per milestone showing:
    -   A table of relevant categories (*Design & doc review*, *Code authoring*,
        *Code review*, *Testing & rollout*, *Closeout*) with active SWE effort
        (working units ok here, milestone total rounded to `0.5w`), wall-clock
        wait, and notes on review stages or CL batching.
    -   Key P50-P90 drivers for that milestone.
5.  **Grounding Notes**: Key findings from `cs`, `issues`, `critique`, calendars
    (aggregated, no private titles), and rotations.
6.  **Risks, Tightening Actions & Assumptions**: Top uncertainties with owner
    and next step, unverified assumptions, and Stage 4 delta math if updating.

## Worked Example: Grounded Stage 3 Schedule

Say a team wants a Stage 3 estimate for **Router Policy Update**
(`example/routing/`) starting Mon 2026-11-02 with two full-time SWEs (`swe_a`,
`swe_b`) and no confirmed allocation override.

1.  **What lookups showed**:
    -   `cs`: `example/routing/OWNERS` uses `set noparent` with external
        `routing-platform-owners`, and touches `.proto`, C++, and config files.
    -   `critique` (`search` + `list-comments` on 4 recent CLs): External
        `OWNERS` review averages ~1.5 business days per stage (P90 ~2.5 days),
        matching our 1-2 day baseline with a slightly slower P90 tail.
    -   `issues`: Four milestones in the bug tree (*Proto and dual-read
        handler*, *Config rollout and canary*, parallel *Telemetry dashboard*,
        and *Post-soak cleanup and docs*), with no effort logged.
    -   `rotations_cli` & `gcalendar`: `swe_a` is primary on-call Week 2 (11/09
        to 11/13). `swe_b` has 2 days off Mon-Tue 11/09-11/10. Week 4 includes
        Thanksgiving (Thu-Fri 11/26-11/27), and a prod freeze runs 12/21 to
        01/01.
2.  **Capacity math (70% focus default)**:
    -   At 70% focus (`0.7` FTE per SWE = `0.14` SWE-weeks per working day,
        `1.4` FTE team total, marked assumed):
        -   Week 1 (11/02-11/06): `swe_a` `0.7w`, `swe_b` `0.7w`.
        -   Week 2 (11/09-11/13): `swe_a` drops to `0.2` FTE (`0.2w`,
            `0.04/day`) on-call; `swe_b` works 3 days (`0.42w`).
        -   Week 3 (11/16-11/20): `0.7w` each.
        -   Week 4 (11/23-11/27): 3 working days (`0.42w` each; Thu-Fri off).
3.  **Milestone and category breakdown (tracking days/tenths internally,
    rounding results to 0.5w)**:
    -   *Core Critical Path*:
        -   **Proto and dual-read handler** (`swe_a`):
            -   *Code authoring*: `0.25w` (~1.5d) P50, `0.45w` (~3d) P90 (LLM
                drafts proto, handler, and tests fast; P90 covers harness
                snags).
            -   *Code review*: Sent as 2 sequential CL batches (proto + `BUILD`
                first, dual-read handler held until Batch 1 approves). Each
                batch needs 2 stages (in-team + external `OWNERS`/readability),
                adding ~3 business days P50 (~5 days P90) per batch plus `0.25w`
                P50 (`0.45w` P90) active fix/rebase time.
            -   *Dates & total*: Raw `0.5-0.9w` → **`0.5-1.0w`**. P50 mails
                Batch 1 Mon 11/02 → clears Thu 11/05; mails Batch 2 Fri 11/06 →
                clears **Wed 11/11** during on-call week. P90 clears Batch 1 Mon
                11/09 → on-call slows Batch 2 authoring until Tue 11/17 → 5
                review days finishes **Tue 11/24**.
        -   **Config rollout and canary** (`swe_a`, after *Proto and dual-read
            handler*):
            -   *Code authoring*: `0.1w` (~0.5d) P50, `0.2w` (~1d) P90.
            -   *Code review*: 1 in-team stage (`0.1w` active; 1-2 days wait).
            -   *Testing & rollout*: `0.1w` P50 (`0.2w` P90) active verify +
                1.5-2.0 calendar weeks staged rollout and soak.
            -   *Dates & total*: Raw `0.3-0.5w` → **`0.5w`**. P50 starts Thu
                11/12 → clears review Mon 11/16 → 1.5-week soak ends **Mon
                11/30** (after holiday weekend). P90 starts Wed 11/25 → skips
                11/26-27 → clears review Wed 12/02 → 2.0-week soak finishes
                **Thu 12/17** (before 12/21 freeze).
    -   *Parallel and Closeout*:
        -   **Telemetry dashboard** (`swe_b`, parallel with *Proto and dual-read
            handler*):
            -   *Code authoring*: `0.45w` (~3d) P50, `0.7w` (~5d) P90.
            -   *Code review*: 1 batch, 1-2 stages (`0.15w` P50, `0.2w` P90
                active; 2-3 business days wait).
            -   *Dates & total*: Raw `0.6-0.9w` → **`0.5-1.0w`**, finishing
                **Fri 11/06** P50 and **Thu 11/12** P90 (stays within `1.4` team
                FTE and off the critical path).
        -   **Post-soak cleanup and docs** (`swe_a`, after *Config rollout and
            canary*):
            -   *Code authoring & review*: Remove rollout flag (`0.1w` P50,
                `0.2w` P90 coding + `0.1w` review, 1-2 days wait).
            -   *Closeout*: Docs and retro (`0.2w` P50, `0.3w` P90).
            -   *Dates & total*: Raw `0.4-0.6w` → **`0.5w`**. P50 starts Mon
                11/30 and finishes **Fri 12/04**. P90 starts Thu 12/17, gets ~1
                day done before the 12/21-01/01 prod freeze blocks flag removal,
                resumes Mon 01/04, and clears review **Mon 2027-01-11**.
4.  **Executive summary totals (rounded to nearest 0.5w)**:
    -   **Core launch** (*Proto and dual-read handler* → *Config rollout and
        canary*): **1.0-1.5 SWE-weeks**, window **2026-11-30 to 2026-12-17**
        (Provisional until 70% focus is confirmed).
    -   **Full closeout** (all 4 milestones): **2.0-3.0 SWE-weeks**, window
        **2026-12-04 to 2027-01-11**.

## Opt-In Handoffs

Show the estimate first and ask before kicking off another skill:

-   **`cashpw-doc-plan`**: Offer when the user wants a persisted 1-2 page
    Project Plan; carry over capacity assumptions, half-week milestone ranges,
    external dependencies, and de-scoping cuts (noting `project-plan.md` caps
    milestones at 4-6 SWE-weeks).
-   **`cashpw-tasks`**: Offer once scope and dates look good to create the
    Buganizer tree, seeding each milestone's `Estimated start` from upstream P90
    completion and `Estimated end` from milestone P90, with P50 dates and effort
    bounds in `Notes`.
-   **`cashpw-tasks-review`**: Suggest at Stage 3 if a draft task plan looks too
    optimistic on parallelism, creates dead-code helper tasks, or misses shared
    file bottlenecks.
