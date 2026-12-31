# Dispatch, spikes, convergence, and recovery

Load for scaling, spikes, bulk rewrites, P0-P3 triage, or recovery.

## Dispatch inputs and clean reviews

-   Pre-code budget (Tier 2+): `Author` logs data shape, one-way contracts
    (`none`), deleted/absorbed code, new-abstraction rationale, and test seams
    at top of its `scratch/` report before editing.
-   Guides (`~/.config/ai/prompts/`): `investigation.md`, `prompts.md`,
    `reviews.md`, `writing/docs.md`, `writing/non-technical.md`,
    `writing/team-docs.md`, `writing/chat.md`, `writing/one-on-one-updates.md`,
    `writing/for-agents.md`, `~/.config/ai/doc-templates/ai-spec.org`
    (`programming.md`/`writing_style.md` only when `rules/` are absent).
-   Clean reviews: omit author scratch notes when dispatching `Critic`,
    `Simplifier`, or `Verifier` (see `SKILL.md`).
-   Flag files: pass multiline or shell-sensitive text (`$...`, backticks,
    quotes) via `scratch/` or `${TMPDIR:-/tmp}` (`--stdin < {file}`, `--file`,
    `-F`).

## Wave folding and scratch hygiene

-   Two-strike flush: on a two-strike stop (`programming.md`; a build error
    moving to a test failure counts as progress), flush `scratch/` before
    spawning a fresh read-only check.
-   Wave folding:
    -   Read only `StartLine=1`..`EndLine=35` (header above `---`), fold settled
        outcomes and non-empty `Follow-ups` into `scratch/state.md` (deep notes
        in `scratch/notes-<topic>.md`, settled scope and
        `## Settled decisions and waivers` in `scratch/goal.md`).
    -   Collapse completed waves to 1 line via `edit_file` and flush state
        before `/compact` or `handoff`.
-   Safe `scratch/archive/` moves:
    -   Check `manage_subagents(Action="list")` before moving `scratch/` files
        so archiving never races an active writer or retained idle worker.
    -   Keep active ledgers (`loop-ledger.md`, `*_ledger.json`), hidden hook
        dotfiles (`.*_state.json`), unconsumed research, and reusable scripts in
        place.
    -   Leave a 1-line `retired:` path pointer in `scratch/state.md` and exclude
        `scratch/archive/` from routine scans.
-   Conflict precedence: resolve disagreements in order
    `live tool state > goal.md > state.md > compaction summary`, surfacing
    irreconcilable scope conflicts before editing plans.

## Scaling, spikes (`branch`/`share`), and bulk rewrites

-   Cap fan-out at `<= 10` background processes; reuse idle workers, calling
    `manage_subagents(Action="kill")` only to remove `branch` or `share`
    workspaces after patch apply or prune near cap.
-   Use `run_workflow` for large uniform read-only fan-outs (write outputs
    `> 45` KiB to `scratch/`, zero edits).
-   Spikes (`Workspace: "branch"` or `"share"`, folded via one `Author`):
    -   For `"share"`, run `jj new {change_id}` first because JJ shares start on
        `@-`.
    -   For `"branch"`, save `scratch/{slug}.patch` before exiting or calling
        `kill`.
    -   Remember that both modes isolate only the repo tree, not `~/.config/` or
        external RPCs.
-   Bulk rewrites: run an end-to-end pilot slice before fan-out, then run a
    blinded `Verifier` against original sources without rewrite instructions.

## P0-P3 convergence and recovery

-   Severity tiers:
    -   `P0`: happy-path break, crash, deadlock, data loss, security flaw, or
        build/test failure
    -   `P1`: reachable silent bug, leak, contract break, or missing
        complex-branch test
    -   `P2`: non-blocking edge case or doc drift
    -   `P3`: nit (omit)
-   Convergence and anti-inflation:
    -   Stop at zero P0/P1 findings and cap fix loops at 3 rounds.
    -   Log Round-2+ blockers
        (`OPEN | RESOLVED_BY_DIFF | REBUTTED_WITH_EVIDENCE`) and dead ends in
        `scratch/loop-ledger.md`.
    -   Never inflate impossible or guarded P2s to P1, re-raise waived choices,
        or invent nits on untouched lines.
-   Recovery:
    -   On `idle` or error wakeup without `send_message`, run
        `manage_subagents(Action="list")` once, read `StartLine=1`..`EndLine=35`
        of `scratch/`, and ping once before respawning.
    -   Read large outputs in slices and use bounded session-log searches (never
        read whole transcript files or poll active subagent logs).
