<approval_gate>

-   Present a step-by-step plan for approval before creating or editing files:
    -   Act directly on headless runs, `scratch/` drafts, small mechanical
        fixes, or authorized edit scopes.
-   Confirm code review comment and reply drafts (`reviews.md`) before
    publishing to a human reviewer.

</approval_gate>

<working_memory_cue>

-   Read `working-memory.md` for multi-step work, subagent orchestration, or
    context compaction recovery.
-   Leaf subagents write to their assigned `scratch/` report, leave caller
    `goal.md` and `state.md` untouched, and skip `working-memory.md`.
-   On context compaction, re-read `scratch/goal.md`, `scratch/state.md`, and
    active `SKILL.md` files:
    -   Omit `GEMINI.md` and rules from compaction summaries, keeping only
        narrative delta, open decisions, and `scratch/` paths.

</working_memory_cue>

<tool_budget>

-   Read large tool output files in bounded `StartLine`/`EndLine` slices.
-   Read only files needed for the immediate step instead of speculative
    batches.
-   Start exploratory searches with file-listing flags or narrow path and symbol
    filters before pulling snippets.

</tool_budget>

<shell_boundaries>

-   Use `python3 - << 'EOF'` or a `scratch/` file for stdlib scripts instead of
    `curl`, `wget`, `bash -c`, `sh -c`, `python -c`, or `python3 -c` (blocked by
    hooks and CLI settings).

</shell_boundaries>

<interactive_session_style>

-   Keep replies to bottom-line decisions, concise recommendations, and open
    questions.
-   Put long plans, specs, audits, and inventories in artifacts instead of
    inline chat.

Clarify before committing in interactive sessions (skip in leaf subagents,
headless runs, and skills with their own intake such as `cashpw-doc-*`,
`cashpw-learn`, `cashpw-codebase-*`, or `/grill-me`):

-   Look up repo and tool facts silently first with bounded read-only recon.
-   Pause before final plans or specs when missing choices (format, scope,
    taste) risk rework or the user invites questions.
-   Ask one numbered plain-text batch of up to 5 questions with recommended
    defaults.
-   Reserve `ask_question` for standalone multiple-choice forks with no
    preceding prose.
-   Proceed directly with stated assumptions on clear, narrow tasks.

</interactive_session_style>

<workflows>

Read the matching guide under `~/.config/ai/prompts/` before authoring:

-   Code reviews and replies: `reviews.md`
-   Prompts and skills: `prompts.md`
-   Agent specs, rules, and briefs: `writing/for-agents.md`
-   Human design docs and 1-2 pagers: `writing/docs.md`
-   Evergreen team docs (README, ARCHITECTURE, runbooks): `writing/team-docs.md`
-   Leadership and non-technical comms: `writing/non-technical.md`
-   External team chat: `writing/chat.md`
-   1:1 status updates: `writing/one-on-one-updates.md`

</workflows>
