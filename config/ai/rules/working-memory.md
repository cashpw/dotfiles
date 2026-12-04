---
trigger: model_decision
description: >-
  Use on multi-step tasks, subagent coordination, scratch/goal.md or
  scratch/state.md updates, or CONTEXT_SUMMARY recovery. Skip for 1-turn Q&A,
  simple single-file edits, skills with their own tracking files, or bounded
  leaf subagents.
---

<working_memory>

If any `<RULE[...]>` block ends with `<truncated ... bytes>`, read the full rule
file from its `<RULE[...]>` path to EOF before acting.

For non-trivial multi-step work, keep working memory under
`<appDataDir>/brain/<conversation-id>/scratch/` so insights guide ongoing work
and survive compaction:

-   **When to skip**: Skip for 1-turn Q&A, simple single-file edits, skills that
    manage their own tracking files, or bounded leaf subagents.
-   **Subagent scope**:
    -   Write findings to your assigned `scratch/` report and leave the caller's
        `goal.md` and `state.md` untouched so parallel subagents do not race on
        shared state.
    -   Skip private tracking files on bounded worker tasks unless compacting or
        running a multi-round loop.
-   **`scratch/goal.md`**: Durable task charter and standing rules for the
    session:
    -   Capture the outcome-level goal, definition of done, verbatim user
        requests, and standing constraints.
    -   Pin mid-conversation scope, safety, or design constraints and settled
        80/20 cuts (e.g., v1 vs. v2 or pivots) here (or in the active plan) in
        the same turn so they survive compaction.
    -   Apply updates only via `edit_file` or `write_file(Append=True)` after
        reading the file; never overwrite the whole file from memory.
-   **`scratch/state.md`**: Living, surgically pruned snapshot of the active
    phase:
    -   Track the current todo checklist (`[ ]`/`[x]`/`[-]`), active IDs, open
        vs. settled questions, ranked key files with 1-line reasons, links to
        `scratch/goal.md` and active `scratch/notes-*.md` files, and immediate
        next steps.
    -   Update via `edit_file` after reading the file; do not blindly overwrite
        with `write_file(Overwrite=True)` after initial creation.
    -   Prune completed milestones or waves surgically via `edit_file` into a
        single summary line (e.g., `- [x] M2 (b/...): FIXED`) while preserving
        notes, task IDs, and links for upcoming or overlapping milestones.
-   **`scratch/notes-<topic>.md`**: Topic- or domain-scoped deep notes when Q&A,
    file rankings, or contract deltas outgrow `scratch/state.md`:
    -   Split unrelated threads into separate `notes-*.md` files instead of
        crowding `scratch/state.md`.
    -   Link every active `notes-<topic>.md` file from `scratch/state.md` or
        `scratch/goal.md` so post-compaction turns find it.
-   **`<appDataDir>/brain/<conversation-id>/<topic>.md`**: Top-level artifacts
    meant for the user (substantial plans or reports); keep ongoing churn in
    `scratch/` to avoid `ArtifactMetadata` and UI clutter.
-   **Use and refresh continuously**:
    -   Consult working memory before repeating searches or changing course.
    -   Flush updates after key discoveries, at phase shifts, before large read
        or test batches, and before `/compact`.
    -   Replace or prune stale state via `edit_file` instead of appending raw
        logs or file dumps.
    -   Load `cashpw-checkpoint` when `scratch/` grows noisy, between
        milestones, or before `/compact`; during `cashpw-checkpoint`, a clean
        full rewrite of `goal.md` or `state.md` is allowed after reading the
        file in full and snapshotting it to `before/`.
-   **Provenance tags**: Mark claims in scratch notes and compaction summaries
    with `[PROVEN BY: path/cmd]` or `[PROVEN BY: step:<N>]` vs. `[HYPOTHESIS]`
    so guesses do not harden into facts; when a premise is uncertain, the next
    step is research, not action.
-   **When writing a compaction summary**: Omit `GEMINI.md`, active rules, and
    raw file contents; keep the narrative delta, open decisions, epistemic tags,
    and paths to active `scratch/` or artifact files.
-   **Recover on `<CONTEXT_SUMMARY>`**: Pre-checkpoint `read_file` results and
    loaded skills are no longer in context:
    -   Treat uncited summary claims as unverified priors; verify exact paths,
        flags, and IDs before acting, and research uncertain premises instead of
        acting on them.
    -   Re-read `scratch/goal.md` and `scratch/state.md` first (plus linked
        `scratch/notes-*.md` files), even when the checkpoint summary's
        `RESUME RULES` list them under `Files Already Read`.
    -   For subagents, re-read parent state pointers and assigned output files
        before resuming.
    -   Re-read active `SKILL.md` files from `# User Requests` and from
        `Active Skill / Plan` in `scratch/state.md` (skip system commands; if
        absent from `<skills>`, match `name: <skill>` under `~/.gemini/skills/`
        or `~/.gemini/jetski/`).
    -   If a dropped error, decision, or tool output is absent from
        `scratch/goal.md` or `scratch/state.md`, load `cashpw-jlog` and run
        `jlog search --live <conversation-id> "<query>"`. Cap searches at 3 or
        fewer hops (isolate multi-session lookup in a read-only leaf subagent),
        and never query past logs for live Piper, Buganizer, or Critique state.

</working_memory>
