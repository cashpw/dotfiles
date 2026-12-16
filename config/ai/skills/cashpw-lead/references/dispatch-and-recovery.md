# Dispatch, spikes, convergence, and recovery

Load this reference when running multi-wave scaling, isolated spikes, bulk
rewrites, severity triage, or waiting and log recovery.

## Pre-code budget and prompt guides

-   Pre-code budget for Tier 2+ code: have `Author` log a brief pre-code budget
    at the top of its `scratch/` report before editing covering core data shape,
    one-way contracts (or `none`), absorbed or deleted code, justification for
    any new abstraction, and test double seams.
-   Local prompt guides under `~/.config/ai/prompts/`: `prompts.md`,
    `reviews.md`, `writing/docs.md`, and `writing/for-agents.md` (pass
    `programming.md` or `writing_style.md` only where `rules/` are absent).
-   AI spec template: `~/.config/ai/doc-templates/ai-spec.org` when authoring AI
    working specs.
-   Human-facing docs: follow `~/.config/ai/prompts/writing/docs.md` for scope
    checks before drafting and reviews by a cold reader, and run `cashpw-edit`
    (`~/.config/ai/skills/cashpw-edit/SKILL.md`) for bounded cold editing passes
    (skip on `ai-spec.org`).

## Flag files, two-strike recovery, and state hygiene

-   Pass multiline descriptions, comments, or shell-sensitive expressions
    (`$...`, backticks, quotes) through files outside the repository under
    `<appDataDir>/brain/<conversation-id>/scratch/` or `${TMPDIR:-/tmp}` (for
    example: `--stdin < {file}`, `--file`, or `-F`) so shell quoting cannot
    mangle them and the working tree stays clean.
-   Follow the two-strike rule: after two consecutive failures with the same
    cause and no new signal, flush state to `scratch/`, stop, and spawn a fresh
    subagent to isolate the blocker (moving from a build error to a test failure
    is progress, not thrashing).
-   Read a short leading `StartLine=1` slice covering Tier 1 (above `---`) of
    completed worker reports at each wave boundary and fold resolved facts into
    `scratch/state.md` (moving deep notes to `scratch/notes-<topic>.md` and
    settled scope boundaries to `scratch/goal.md` per `working-memory.md`).
-   Collapse completed waves or milestones via `edit_file` into a single summary
    line (for example: `"- [x] M2 (#123): done"`) while keeping notes and IDs
    for upcoming waves.
-   Run `cashpw-checkpoint` (fast hygiene reset) at multi-change or multi-wave
    milestones, escalating to deep course-correction when recurring review
    misses, contradictions, or upstream shifts appear.
-   Flush `scratch/state.md` and `scratch/goal.md` near context limits (or run a
    fast `cashpw-checkpoint` hygiene pass if `scratch/` is bloated and headroom
    permits), then suggest `/compact` or load `handoff` for a fresh session.

## Scaling and cleanup

-   Keep `invoke_subagent` wave fan-out small and focused (staying at 10 or
    fewer background processes total) for mixed discovery, critique, and serial
    edits.
-   Retain idle workers across waves for reuse or clarification. Call
    `manage_subagents(Action="kill")` only to delete isolated `branch` or
    `share` workspaces after patch application, or to prune finished workers
    when approaching the 10-process ceiling.
-   Reserve `run_workflow` for large uniform read-only fan-outs that would crowd
    the 10-process cap, writing outputs over 45 KiB to `scratch/` with zero repo
    edits.

## Isolated spikes (`branch` and `share`)

-   Prototype risky spikes in `Workspace: "branch"` or `Workspace: "share"`,
    then fold winners back via one `Author`.
-   Have `share` subagents run `jj new {change_id}` first because Jujutsu shares
    start on `@-`.
-   Have `branch` subagents save `scratch/{slug}.patch` before exit or `kill`.
-   Keep host-local paths (`~/.config/`) and external RPCs out of isolated spike
    assumptions because `branch` and `share` isolate only the repository working
    tree.

## Bulk-rewrite safety gates

-   Run a small representative pilot slice and verify outputs end-to-end before
    fanning out any repetitive migration or bulk rewrite across a multi-file or
    multi-target batch so tricky seams or prompt distortion surface early.
-   Have a fresh `Verifier` run a blinded check comparing outputs directly
    against original sources without seeing the rewrite instructions after bulk
    rewrites so systematic distortion introduced by the prompt or dropped
    caveats are caught.

## Stopping based on severity (P0-P3)

-   P0 (blocker): happy-path or common breakage, crash, deadlock, data loss,
    security flaw, or build and test failure.
-   P1 (major): reachable silent bug, resource leak, contract break, or missing
    coverage on complex branching.
-   P2 (minor): non-blocking edge case or doc drift; keep optional notes brief
    and selective.
-   P3 (nit): style or speculative nit, omitted.

## Convergence and anti-inflation

-   Converge and stop once zero P0 and zero P1 findings remain (skip perpetual
    fix rounds on P2 or P3), capping fixes at 3 rounds and tracking Round-2+
    blockers (`OPEN | RESOLVED_BY_DIFF | REBUTTED_WITH_EVIDENCE`) and dead ends
    in `scratch/loop-ledger.md`.
-   Keep severity honest across re-reviews: never promote a P2 whose
    precondition is impossible or that is already guarded upstream to P1 to
    justify another pass, and do not re-raise resolved or waived choices or
    invent new nitpicks on untouched lines.

## Waiting recovery and log reads

-   Output at most one short status line and end your turn with zero tool calls
    while waiting on subagents or background commands so the runtime suspends
    until wakeup.
-   Call `manage_subagents(Action="list")` once, read a short leading
    `StartLine=1` slice (for example: `EndLine=35`) covering Tier 1 above `---`
    of the target `scratch/` file, and ping once before respawning on an `idle`
    or error wakeup without `send_message`.
-   Wait for `send_message` before reading or listing `scratch/`, and read large
    tool-output files only in bounded `StartLine`/`EndLine` slices.
-   Use bounded local session-log searches for recovery after compaction or from
    past sessions, never running whole-file `read_file` on raw session
    transcript logs or reading or polling active subagent logs.
-   Read a short leading `StartLine=1` slice (for example: `EndLine=35`)
    covering Tier 1 above `---` first on completed reports, read targeted Tier-2
    sections directly when small, and spawn a `Synthesizer` only when multiple
    long reports would bloat Lead context.
