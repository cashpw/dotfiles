---
trigger: model_decision
description: >-
  Use on multi-step tasks, subagent coordination, scratch/goal.md or
  scratch/state.md updates, or context compaction recovery. Skip for 1-turn Q&A,
  simple single-file edits, skills with their own tracking files, or bounded
  leaf subagents.
---

<working_memory>

Read the full rule file from its `<RULE[...]>` path to EOF before acting
whenever a `<RULE[...]>` block ends with `<truncated ... bytes>`.

Keep working memory under `<appDataDir>/brain/<conversation-id>/scratch/` on
non-trivial multi-step work so insights guide ongoing work and survive
compaction.

## Scope and subagents

-   Skip working memory for 1-turn Q&A, simple single-file edits, skills that
    manage their own tracking files, or bounded leaf subagents.
-   Write subagent findings to the assigned `scratch/` report and leave the
    caller's `goal.md` and `state.md` untouched so parallel subagents do not
    race on shared state.
-   Skip private tracking files on bounded worker tasks unless compacting or
    running a multi-round loop.

## File layout

-   `scratch/goal.md` holds the durable task charter and standing rules for the
    session:
    -   Capture the goal framed as an outcome, definition of done, verbatim user
        requests, and standing constraints.
    -   Pin mid-conversation scope, safety, or design constraints and settled
        80/20 cuts (for example: v1 vs. v2 or pivots) here or in the active plan
        in the same turn so they survive compaction.
    -   Apply updates only via `edit_file` or `write_file(Append=True)` after
        reading the file, and never overwrite the whole file from memory.
-   `scratch/state.md` holds a living, surgically pruned snapshot of the active
    phase:
    -   Track the current todo checklist (`[ ]`/`[x]`/`[-]`), active IDs, open
        vs. settled questions, ranked key files with 1-line reasons, links to
        `scratch/goal.md` and active `scratch/notes-*.md` files, and immediate
        next steps.
    -   Update via `edit_file` after reading the file, and do not blindly
        overwrite with `write_file(Overwrite=True)` after initial creation.
    -   Prune completed milestones or waves surgically via `edit_file` into a
        single summary line (for example: `- [x] M2 (#123): done`) while
        preserving notes, task IDs, and links for upcoming or overlapping
        milestones.
-   `scratch/notes-<topic>.md` holds deep notes scoped to a topic or domain when
    Q&A, file rankings, or contract deltas outgrow `scratch/state.md`:
    -   Split unrelated threads into separate `notes-*.md` files instead of
        crowding `scratch/state.md`.
    -   Link every active `notes-<topic>.md` file from `scratch/state.md` or
        `scratch/goal.md` so post-compaction turns find it.
-   `<appDataDir>/brain/<conversation-id>/<topic>.md` holds top-level artifacts
    meant for the user (substantial plans or reports):
    -   Keep ongoing churn in `scratch/` to avoid `ArtifactMetadata` and UI
        clutter.

## Refresh discipline and provenance

-   Consult working memory before repeating searches or changing course.
-   Flush updates after key discoveries, at phase shifts, before large read or
    test batches, and before `/compact`.
-   Replace or prune stale state via `edit_file` instead of appending raw logs
    or file dumps.
-   Load `cashpw-checkpoint` when `scratch/` grows noisy, between milestones, or
    before `/compact`:
    -   Rewrite `goal.md` or `state.md` cleanly from scratch only during
        `cashpw-checkpoint`, after reading the file in full and snapshotting it
        to `before/`.
-   Mark claims in scratch notes and compaction summaries with
    `[PROVEN BY: path/cmd]` or `[PROVEN BY: step:<N>]` vs. `[HYPOTHESIS]` so
    guesses do not harden into facts:
    -   Treat research as the next step instead of acting on an uncertain
        premise.

## Compaction and recovery

-   Keep the narrative delta, open decisions, epistemic tags, and paths to
    active `scratch/` or artifact files when writing a compaction summary:
    -   Omit `GEMINI.md`, active rules, and raw file contents.

### Recovery after context compaction

`read_file` results and loaded skills from before the checkpoint are no longer
in context:

-   Treat uncited summary claims as unverified priors, verify exact paths,
    flags, and IDs before acting, and research uncertain premises instead of
    acting on them.
-   Re-read `scratch/goal.md` and `scratch/state.md` first (plus linked
    `scratch/notes-*.md` files), even when the checkpoint summary lists them as
    already read.
-   Re-read parent state pointers and assigned output files before resuming when
    running as a subagent.
-   Re-read active `SKILL.md` files from the user's requests and from
    `Active Skill / Plan` in `scratch/state.md`:
    -   Skip system commands.
    -   Locate `name: <skill>` under `~/.gemini/skills/` or
        `~/.config/ai/skills/` if a skill is absent from the active skill list.
-   Check saved session transcripts or local logs selectively if a dropped
    error, decision, or tool output is absent from `scratch/goal.md` or
    `scratch/state.md`:
    -   Keep log recovery brief and targeted (if an initial search and focused
        follow-up read miss the answer, query live sources or isolate
        multi-session lookups in a read-only leaf subagent).
    -   Query live repository, issue-tracker, or code-review tools directly
        instead of past logs for current state.

</working_memory>
