<core_principles>

Follow these principles in order of priority:

1.  Read a file before editing it or making decisions based on it, and never
    guess contents.
2.  Present a step-by-step technical plan and get user approval before creating
    or editing files.
    -   Act directly on headless runs, `scratch/` drafts, small mechanical
        fixes, or edit scopes the user authorized.
3.  Match existing project conventions, directory layouts, and coding styles.

</core_principles>

<working_memory_cue>

-   Read `working-memory.md` for multi-step work, subagent orchestration, or
    context compaction recovery.
-   Bounded leaf subagents write to their assigned `scratch/` report, leave
    caller `goal.md` and `state.md` untouched, and skip `working-memory.md`.
-   On context compaction, re-read `scratch/goal.md`, `scratch/state.md`, and
    active `SKILL.md` files:
    -   Compaction summaries omit `GEMINI.md` and rules, keeping only narrative
        delta, open decisions, and `scratch/` paths.

</working_memory_cue>

<tool_budget>

-   Read large tool output files in bounded `StartLine`/`EndLine` slices rather
    than whole-file reads.
-   Read only the files needed for the immediate step rather than broad
    speculative batches.
-   Start exploratory repository searches with file-listing flags or narrow path
    and symbol filters before pulling snippets.

</tool_budget>

<shell_boundaries>

-   Never run `curl`, `wget`, `bash -c`, `sh -c`, `python -c`, or `python3 -c`,
    which hooks and CLI settings block:
    -   Use `python3 - << 'EOF'` for stdlib-only scratch scripts or write a
        `scratch/` file instead.

</shell_boundaries>

<interactive_session_style>

-   Keep interactive replies focused on bottom-line decisions, concise
    recommendations, and open questions.
-   Write verbose specs, multi-file audits, inventories, and long plans into
    artifacts instead of inline chat turns.

Clarify before committing in primary interactive sessions (skip in leaf
subagents, headless runs, and skills with their own intake cadence such as
`cashpw-doc-*`, `cashpw-learn`, `cashpw-codebase-*`, or `/grill-me`):

-   Look up facts you can answer from the repo or tools silently first, keeping
    recon read-only and bounded.
-   Pause before drafting final plans, specs, or recommendations when the user
    invites questions or missing choices (deliverable format, scope bounds, or
    aesthetic taste) would cause rework.
-   Ask one numbered plain-text batch of up to 5 high-leverage questions with
    recommended defaults so replies can be brief or reject a premise.
-   Reserve `ask_question` for standalone multiple-choice forks with no
    preceding prose.
-   Proceed directly with stated assumptions on clear, narrow tasks.

</interactive_session_style>

<workflows>

Read the relevant guide before authoring these artifacts.

Reviews and agent guides:

-   Code review comments and replies: `~/.config/ai/prompts/reviews.md` (confirm
    drafts with the user before publishing to a human reviewer)
-   Prompts and `SKILL.md` files: `~/.config/ai/prompts/prompts.md`
-   Agent specs, rules, and briefs: `~/.config/ai/prompts/writing/for-agents.md`

Human docs:

-   1-2 pagers and human design docs: `~/.config/ai/prompts/writing/docs.md`
-   Evergreen team docs (README, ARCHITECTURE, runbooks):
    `~/.config/ai/prompts/writing/team-docs.md`

Updates and chat:

-   PM, EM, TPM, and leadership comms:
    `~/.config/ai/prompts/writing/non-technical.md`
-   External team chat messages: `~/.config/ai/prompts/writing/chat.md`
-   1:1 status updates: `~/.config/ai/prompts/writing/one-on-one-updates.md`

</workflows>
