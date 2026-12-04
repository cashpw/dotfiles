---
name: cashpw-estimate
description: >-
  Estimates P50-P90 SWE-week effort and milestone dates from pitches, design
  docs, or plans. Use when sizing projects, splitting launch scope, checking
  PTO/on-call impact, or updating schedules. Don't use for drafting/reviewing
  docs, filing bugs, or auditing DAGs.
---

# Project Estimation

Turn pitches, design docs, task plans, and live bug trees into P50-P90 SWE-week
ranges and realistic calendar dates. Ground every estimate in real code,
`OWNERS`, review speeds, and team calendars instead of guessing.

## Core Rules

-   **Use milestone names, not numbers**:
    -   Refer to milestones by what they ship (like *Dual-write handler* or
        *Canary rollout*), not `M1` or `M2`.
    -   If a doc or bug already uses numbers, lead with the milestone name so
        readers immediately see what each checkpoint delivers.
-   **Split core launch from follow-ups**:
    -   Separate the critical path needed to ship from parallel work and
        post-launch cleanup.
    -   Otherwise cleanup bugs make the real ship date look later than it is.
-   **Size around clear deliverables**:
    -   Give each milestone a concrete deliverable and its own P50-P90 window so
        schedule drift shows up early.
-   **Round results to the nearest half-week**:
    -   Compute intermediate math in days or tenths of a week so small waits add
        up properly.
    -   Round every reported milestone, chunk, and total effort number to the
        nearest half-week (`0.5w`, `1.0w`, `1.5w`, ...), with `0.5w` as the
        floor for non-zero items.
-   **Explain the P50-P90 gap with real risks**:
    -   Derive the spread from actual technical, review, or calendar risks
        rather than slapping on a blanket 1.5x or 2x multiplier.
-   **Mark early estimates Provisional**:
    -   Mark Stages 1-2 (and any estimate with unconfirmed staffing, partner
        dates, or an open prototype gate) Provisional so guesses don't turn into
        silent commitments.
    -   Mark Stage 3 or later Committed only after checking real staffing,
        dependencies, and calendars.
-   **Stay big-picture, but name real blockers**:
    -   Skip routine unit tests and helper classes, while still calling out real
        `OWNERS`, `BUILD`, shared-file, or bug blockers that force work to go
        one step at a time.

## Time Categories and What Drives Schedules

Break each milestone into the categories that apply. Track **active SWE effort**
separately from **wall-clock wait** so review or soak delays don't get confused
with hands-on coding hours:

-   **Design & doc review**:
    -   Writing specs, getting design, privacy, or launch sign-offs, and
        aligning partner teams.
-   **Code authoring** (usually the shortest part):
    -   Writing code and unit tests.
    -   LLMs write code and tests fast now, so keep P50 authoring lean instead
        of using pre-LLM sizing.
    -   Only widen P90 coding when hitting tricky debugging, unfamiliar legacy
        code, or clunky test harnesses.
-   **Code review** (often the longest part):
    -   Mailing CLs, waiting through review stages, fixing comments, and sending
        the next batch.
    -   Reviewers get a polite 24-hour grace period before you bug them, so each
        review round starts with about a day of wait.
    -   As a rough starting point (not a hard rule), budget 1 to 2 business days
        per review stage whenever a CL goes out, and tune it with real
        `critique` data when available.
    -   Count every sequential stage: one CL needing in-team, cross-team, and
        `OWNERS` (or readability) approval can easily sit for 3 to 6+ business
        days before landing.
    -   Watch for CL holding: engineers often wait for earlier CLs to get
        approved before sending the next batch out, which serializes work and
        shrinks parallelism.
-   **Testing & rollout**:
    -   Integration tests, staged pushes (`dev` → `staging` → `autopush` →
        `prod`), canary soaks, two-step schema migrations, backfills, data
        parity checks, and quota or launch SLAs.
    -   Faster coding cannot shrink these wall-clock floors.
-   **Closeout**:
    -   Updating docs, writing the retro, and filing or finishing post-soak flag
        and cleanup bugs.

## Turning Effort Into Dates

-   **Assume 70% focus per engineer**:
    -   Default to `0.7` effective FTE per full-time SWE (marked assumed unless
        the user confirms another number).
    -   The other 30% goes to routine meetings, email, and ad-hoc reviews.
-   **Cap parallel work at team FTE**:
    -   Make sure concurrent streams never use more effective FTE than the team
        has.
-   **Subtract big blackouts separately**:
    -   Pull out primary on-call shifts, PTO, holidays, fixit weeks, and prod
        freezes across the target dates.
    -   If P50 finishes right before a holiday or freeze, push P90 past the
        whole blackout.
-   **Chain milestone dates in order**:
    -   Start each critical-path milestone's P50 date after the previous P50
        finishes, and its P90 date after the previous P90 finishes.

## Stage Lookups

Load [stage playbooks and worked example](references/stage-playbooks.md) for
stage guidance, burn-rate updates, and artifact layout. Run only the
[read-only lookups](references/grounding-checklist.md) needed for the active
stage:

-   **Stage 1 (Napkin math)**: Run `cs` only if a target directory is named;
    skip bugs, Critique, calendars, and rotations unless a specific item is
    cited.
-   **Stage 2 (Design)**: Run `cs` on target packages, plus `issues` and
    `critique` if a bug or prior CLs exist; check calendars or rotations only
    for named people.
-   **Stage 3 (Pre-implementation)**: Run all relevant lookups (`cs`, `issues`,
    `critique`, `gcalendar`, `rotations_cli`) to verify the dependency graph,
    shared files, real review turnaround, and team availability.
-   **Stage 4 (Mid-flight update)**: Run `issues` and `critique` for blockers,
    finished work, and stuck CLs, plus `gcalendar` and `rotations_cli` for
    upcoming blackouts (run `cs` only if scope shifted into new directories).

If inputs span stages, anchor to the highest verified stage and flag unverified
pieces. Only ask clarifying questions when missing scope blocks even a rough
range; otherwise ship the provisional estimate with clear assumptions.

## Privacy and Math Checks

-   **Keep private notes out of CitC**:
    -   Store raw lookup notes and scratch math in reasoning or
        `<appDataDir>/brain/<conversation-id>/scratch/`, never inside CitC repo
        files (CitC snapshots are world-readable).
-   **Keep calendars private**:
    -   Roll PTO and on-call drag into capacity percentages or blackout dates;
        never print private meeting titles or personal PTO reasons.
-   **Sanity-check the numbers**:
    -   Confirm P50 <= P90 on every milestone and total.
    -   Confirm downstream dates start after upstream finishes, P90s clear
        blackouts, reported efforts sit on half-week steps, and unverified
        inputs are listed as assumptions.

## Output: Quick Summary in Chat, Details in Artifact

Split the output so chat stays crisp and big-picture while the artifact holds
all the backing work:

-   **Artifact (`<appDataDir>/brain/<conversation-id>/estimate.md`)**:
    -   Write the full breakdown here: staffing and blackout math, per-milestone
        category tables (showing active effort and wall-clock wait), CL batch
        and review-stage assumptions, grounding findings, full risks and
        tightening steps, and Stage 4 delta math.
    -   Use finer units (days or tenths of a week) inside the working math if
        needed, and round reported milestone, chunk, and total results to the
        nearest half-week.
-   **Chat (executive summary)**:
    -   Keep chat plain, concise, and high-level (no `<details>` blocks, and
        drop empty sections):
        -   **Headline**: Project name, stage, Provisional or Committed status,
            and core shipping vs. full closeout totals (half-week precision).
        -   **Milestones**: Summary table with milestone name, P50-P90 effort
            (nearest half-week), P50-P90 calendar dates, and main bottleneck
            (for Stage 1 Solution Alternatives, compare options side by side).
        -   **What drives the schedule**: Short plain-English explanation of why
            it takes this long (like multi-stage reviews, soak floors, or
            blackouts).
        -   **Top risks & next steps**: Biggest unknowns paired with concrete
            ways to shrink the range (quick check, time-boxed spike, or MVP
            gate) and owner.
        -   **Key assumptions & Stage 4 delta**: Main unverified inputs; for
            mid-flight updates, prior vs. updated remaining effort and dates,
            net shift, and main reason.
        -   **Artifact path**: Print
            `<appDataDir>/brain/<conversation-id>/estimate.md` as raw inline
            code, never as a markdown link or bare filename.
        -   **Handoffs**: Mention `cashpw-doc-plan`, `cashpw-tasks`, or
            `cashpw-tasks-review` only when relevant to the user's next step.
