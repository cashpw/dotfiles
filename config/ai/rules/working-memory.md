---
trigger: model_decision
description: >-
  Use on multi-step tasks, subagent coordination, scratch/goal.md or
  scratch/state.md updates, or context compaction recovery. Skip for 1-turn Q&A,
  simple single-file edits, skills with their own tracking files, or bounded
  leaf subagents.
---

<working_memory>

Read the full file from its `<RULE[...]>` path to EOF before acting whenever a
`<RULE[...]>` block ends with `<truncated ... bytes>`.

Keep working memory under `<appDataDir>/brain/<conversation-id>/scratch/` on
multi-step work so decisions survive compaction. Skip for 1-turn Q&A, simple
edits, skills with their own tracking files, or bounded leaf subagents (write
only to your assigned `scratch/` report; leave caller `goal.md` and `state.md`
untouched).

## Files and updates

-   `scratch/goal.md`: outcome goal, definition of done, verbatim requests,
    standing constraints, and settled 80/20 cuts (pin mid-conversation scope or
    design pivots in the same turn).
-   `scratch/state.md`: checklist (`[ ]`/`[x]`/`[-]`), `Active Skill / Plan`,
    IDs, open vs. settled questions, ranked key files, links to `goal.md` and
    `scratch/notes-*.md`, and next steps:
    -   Pin exact file paths for active orchestration skills and workflow or
        domain guides; omit paraphrased guide summaries, because paraphrasing
        suppresses full reloads after compaction.
-   `scratch/notes-<topic>.md`: deep notes linked from `state.md` or `goal.md`;
    put user-facing plans and reports in
    `<appDataDir>/brain/<conversation-id>/<topic>.md`.
-   Read `goal.md` or `state.md` first; never blindly overwrite either with
    `write_file(Overwrite=True)` after creation.
-   Flush updates at phase shifts, before large test batches, and before
    `/compact`. Move finished wave reports to `scratch/archive/` and trim
    `state.md` into one-line wave summaries before `/compact`.
-   Tag scratch claims and compaction summaries `[PROVEN BY: path/cmd]` or
    `[PROVEN BY: step:<N>]` vs. `[HYPOTHESIS]`; research uncertain premises
    before acting.

## Compaction recovery

<!-- Temporary scaffolding: delete once platform retention covers non-CLI skills and guides. -->

Keep only narrative delta, open decisions, epistemic tags, active `scratch/` or
artifact paths, and pinned skill or guide file paths in compaction summaries;
omit `GEMINI.md`, rules, paraphrased guide text, and file dumps. After
compaction, prior reads and loaded skills are gone:

-   Re-read `scratch/goal.md`, `scratch/state.md`, linked `scratch/notes-*.md`,
    and any active orchestration skill or pinned guide paths listed in
    `scratch/state.md` immediately on resume instead of waiting for a matching
    tool call, even if listed as already read:
    -   Subagents re-read parent pointers and assigned outputs instead of caller
        `goal.md` or `state.md`.
-   Resolve any active skill named in user requests or `Active Skill / Plan`
    (skip system commands) from the active skill list, or locate `name: <skill>`
    under `~/.gemini/skills/` or `~/.config/ai/skills/` if its path is absent.
-   Treat uncited claims as priors; verify paths, flags, and IDs before acting.
-   Check saved logs only for dropped errors, decisions, or tool outputs absent
    from `goal.md` or `state.md` (stop after one search plus one follow-up read,
    or isolate multi-session lookups in a read-only leaf subagent); query live
    repo, issue-tracker, or review tools for current state.

</working_memory>
