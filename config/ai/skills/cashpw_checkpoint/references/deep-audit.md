# Deep course-correction audit

Apply these checks across coding, debugging, design-doc, and research sessions
during a deep course-correction in `cashpw-checkpoint`, omitting clean sections.

## 1. Recurring friction and root fixes

-   Cluster repeated rework, verification failures, or review misses from
    `scratch/` reports and VCS or review history by root cause.
-   Fix or delete the root rule, spec, or worker brief instead of stacking
    another prohibition on top:
    -   Update or delete session-local constraints and worker briefs directly
        (after approval in interactive sessions).
    -   Queue repository rules or working-spec changes as concrete follow-ups in
        `scratch/state.md`, and log 1-line permanent skill improvements for
        `cashpw-skill-retro`.
-   Extract multi-step shell commands repeated across turns into a compact
    stdlib-only `scratch/` helper (or subcommand on an existing helper) and
    smoke-test it.

## 2. Outcome return on investment (ROI) and claim sanity

### Progress and consistency

-   Compare real progress toward the goal against effort, review rounds, and
    workflow ceremony.
-   Compare `scratch/state.md` and `scratch/notes-*.md` against active specs and
    top-level user artifacts to catch drift between duplicated docs.
-   Spot-check completed slices or drafts for cross-slice consistency so later
    work stays aligned with settled standards.

### Claims and metrics

-   Verify `[HYPOTHESIS]` claims have not silently hardened into uncited facts
    without `[PROVEN BY:]` evidence.
-   Confirm session metrics and checks still measure the real goal rather than a
    stale proxy.

## 3. Remaining queue and upstream shifts

-   Spot-check the immediate next slice against fresh `HEAD` or settled
    decisions to catch stale assumptions before execution.
-   Split upcoming work that bundles risky foundational changes with broad
    mechanical rollout.
-   Reorder remaining items by outcome impact and unblocking value, moving
    low-ROI work into `## Deferred / Out of Scope`.

## Parallel fan-out (opt-in)

Use parallel critics only when active scratch notes and reports would crowd
inline context and ample context headroom remains. Never run parallel critics
right before `/compact` because they burn remaining headroom and risk compacting
mid-wave.

### Dispatch setup

-   Dispatch read-only critics directly with `TypeName: "self"`,
    `Role: "Critic"`, and `Model: "inherit"`.
-   Instruct each critic to run in read-only leaf mode (zero repo edits,
    external writes, `ask_question`, or nested subagents) and return a
    `send_message` summary of at most 5 lines (status, 1-line summary, report
    path).
-   Verify active processes (`manage_subagents` plus `manage_task` plus new
    workers) stay at 10 or fewer.
-   Compute `{n}` and write `scratch/archive/checkpoint-{n}/in-flight.md` with
    `{n}` before dispatching workers, then append the returned critic
    conversation IDs once dispatch completes.

### Paths, outputs, and reconciliation

-   Resolve `{skill_dir}` to the directory containing the `SKILL.md` you loaded,
    and pass explicit parent paths (`<appDataDir>/brain/<conversation-id>`) plus
    `{skill_dir}/references/deep-audit.md` so workers never resolve
    `<conversation-id>` to their own UUID.
-   Route critic reports into `scratch/archive/checkpoint-{n}/critics/` and
    require clean lenses to report `HEALTHY`.
-   Remove `scratch/archive/checkpoint-{n}/in-flight.md` when no reset runs.
-   Reconcile critic findings using the conflict-precedence rule in Step 3 of
    `SKILL.md`.
