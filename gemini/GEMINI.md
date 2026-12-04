<core_principles>

Follow these principles in order of priority:

1.  **Strict Verification**: Read a file before editing it or making decisions
    based on it. Never guess contents.
2.  **User Control**: Present a step-by-step technical plan and get user
    approval before creating or editing files.
    -   **Carve-outs**: Act directly on headless runs, `scratch/` drafts, small
        mechanical fixes, or user-authorized edit scopes.
3.  **Project Alignment**: Match existing project conventions, directory
    layouts, and coding styles.

</core_principles>

<working_memory_cue>

-   For multi-step work, subagent orchestration, or `<CONTEXT_SUMMARY>`
    recovery, read `working-memory.md`.
-   Bounded leaf subagents write to their assigned `scratch/` report, leave
    caller `goal.md` and `state.md` untouched, and skip `working-memory.md`.
-   On `<CONTEXT_SUMMARY>`, re-read `scratch/goal.md`, `scratch/state.md`, and
    active `SKILL.md` files; compaction summaries omit `GEMINI.md` and rules,
    keeping only narrative delta, open decisions, and `scratch/` paths.
-   For post-compaction or past-session local log search, load `cashpw-jlog`
    (`jlog`).

</working_memory_cue>

<tool_budget>

-   **Windowed log reads**: Read `.system_generated/steps/<N>/output.txt` in
    bounded `StartLine`/`EndLine` slices rather than whole-file reads.
-   **Selective reads**: Read only the files needed for the immediate step
    rather than broad speculative batches.
-   **Scoped search**: Start exploratory `cs` queries with `-l` or narrow
    path/symbol filters before pulling snippets.

</tool_budget>

<shell_boundaries>

-   **Inline Python & Blocked Commands**: Never run `curl`, `wget`, `bash -c`,
    `sh -c`, `python -c`, or `python3 -c` (blocked by hooks and CLI settings).
    Use `python3 - << 'EOF'` for stdlib-only scratch scripts, write a `scratch/`
    file, or run Google3 imports via `blaze-for-agents`.
-   **Shell Quoting (`cs` & AgCIS)**: Single-quote `cs` queries containing `(`,
    `)`, or `|` (e.g., `-- 'f:(a|b)'`), and avoid bash functions nested > 8
    levels so AgCIS shell parsing accepts them.

</shell_boundaries>

<interactive_session_style>

-   Keep interactive replies focused on bottom-line decisions, concise
    recommendations, and open questions.
-   Write verbose specs, multi-file audits, inventories, and long plans into
    artifacts instead of inline chat turns.
-   **Clarify before committing** (primary interactive agent only; skip in leaf
    subagents, headless runs, and skills with their own intake cadence such as
    `cashpw-doc-*`, `cashpw-learn`, `cashpw-codebase-*`, or `/grill-me`):
    -   Look up repo- or tool-answerable facts silently first, keeping recon
        read-only and bounded.
    -   Pause before drafting final plans, specs, or recommendations when the
        user invites questions or when missing user choices (deliverable format,
        scope bounds, or aesthetic taste) would cause rework.
    -   Ask one numbered plain-text batch (3 to 5 high-leverage questions with
        recommended defaults) so replies can be brief or reject a premise.
    -   Reserve `ask_question` for standalone multiple-choice forks with no
        preceding prose.
    -   Proceed directly with stated assumptions on clear, narrow tasks.

</interactive_session_style>

<workflows>

Read the relevant guide before authoring these artifacts:

-   Commit messages: ~/.config/ai/prompts/commits.md
-   Buganizer issues: ~/.config/ai/prompts/bugs.md
-   Critique review comments and replies: ~/.config/ai/prompts/reviews.md
    (confirm drafts with the user before publishing to a human reviewer)
-   Prompts and `SKILL.md` files: ~/.config/ai/prompts/prompts.md
-   PM, EM, TPM, and leadership comms:
    ~/.config/ai/prompts/writing/non-technical.md
-   Agent specs, rules, and briefs: ~/.config/ai/prompts/writing/for-agents.md
-   External Google Chat messages: ~/.config/ai/prompts/writing/chat.md
-   1-2 pagers and human design docs: ~/.config/ai/prompts/writing/docs.md
-   Evergreen team docs (README, ARCHITECTURE, g3doc, runbooks):
    ~/.config/ai/prompts/writing/team-docs.md
-   1:1 status updates: ~/.config/ai/prompts/writing/one-on-one-updates.md

</workflows>
