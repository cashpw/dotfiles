# Deep Course-Correction Audit

Apply these checks across coding, debugging, design-doc, and research sessions
during a Deep Course-Correction in `cashpw-checkpoint`, omitting clean sections.

## 1. Recurring Friction & Root Fixes

-   Cluster repeated rework, verification failures, or review misses from
    `scratch/` reports and VCS or review history by root cause.
-   Identify the root rule, spec, or worker brief to fix or delete instead of
    stacking another prohibition on top:
    -   Fix or delete session-local constraints and worker briefs directly
        (after approval in interactive sessions).
    -   Queue repository rules or working-spec changes as concrete follow-ups in
        `scratch/state.md`, and log 1-line permanent skill improvements for
        `cashpw-skill-retro`.
-   Extract multi-step shell commands repeated across several turns into a
    compact stdlib-only `scratch/` helper (or subcommand on an existing helper)
    and smoke-test it.

## 2. Outcome ROI & Claim Sanity

-   Compare real progress toward the goal against effort, review rounds, and
    workflow ceremony.
-   Check for dual-copy doc drift by comparing `scratch/state.md` and
    `scratch/notes-*.md` against active specs and top-level user artifacts.
-   Spot-check completed slices or drafts for cross-slice consistency so later
    work does not drift from settled standards.
-   Verify `[HYPOTHESIS]` claims have not silently hardened into uncited facts
    without `[PROVEN BY:]` evidence.
-   Confirm any session metrics or checks still measure the real goal rather
    than a stale proxy.

## 3. Remaining Queue & Upstream Shifts

-   Spot-check the immediate next slice against fresh `HEAD` or settled
    decisions to catch stale assumptions before execution.
-   Split upcoming work that bundles risky foundational changes with broad
    mechanical rollout.
-   Reorder remaining items by outcome impact and unblocking value, moving
    low-ROI work into `## Deferred / Out of Scope`.

## Parallel Fan-Out (Opt-In)

Use parallel critics only when active scratch notes and reports would crowd
inline context and ample context headroom remains (never right before
`/compact`, because parallel critics burn remaining headroom and risk compacting
mid-wave):

-   Dispatch read-only critics directly with `TypeName: "self"`,
    `Role: "Critic"`, and `Model: "inherit"`.
-   Instruct each critic to run in read-only leaf mode (zero repo edits,
    external writes, `ask_question`, or nested subagents) and return a
    `< 5`-line `send_message` summary (status, 1-line summary, report path).
-   Verify active processes (`manage_subagents` plus `manage_task` plus new
    workers) stay at 10 or fewer.
-   Compute `{n}` and write `scratch/archive/checkpoint-{n}/in-flight.md` with
    `{n}` before dispatching workers, then append the returned critic
    conversation IDs once dispatch completes.
-   Resolve `{skill_dir}` to the directory containing the `SKILL.md` you loaded,
    and pass explicit parent paths (`<appDataDir>/brain/<conversation-id>`) plus
    `{skill_dir}/references/deep-audit.md` so workers never resolve
    `<conversation-id>` to their own UUID.
-   Route critic reports into `scratch/archive/checkpoint-{n}/critics/` and
    require clean lenses to report `HEALTHY`.
-   Remove `scratch/archive/checkpoint-{n}/in-flight.md` if no reset runs.
-   Reconcile critic findings using the conflict-precedence rule in Step 3 of
    `SKILL.md`.
