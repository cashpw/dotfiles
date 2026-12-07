---
name: cashpw-note
description: >-
  Captures a short self-improvement note in a local inbox for weekly review.
  Use when saving a useful CLI recipe, stale guidance, tone mismatch, or
  repeated workflow gap observed in this session. Don't use for editing
  repository skills or prompts directly, filing issue-tracker bugs, or running
  a full skill retrospective (use cashpw-skill-retro).
disable-model-invocation: true
---

# Self-improvement note

Append one concrete improvement note from this session to the local inbox at
`~/.local/state/ai/self-improve/notes.jsonl` so weekly review can surface
recurring patterns without interrupting the current task.

## Ground rules

### Storage and scope

-   Write notes only to the local inbox outside version-controlled or shared
    workspaces so scratch notes stay private and out of repository history.
-   Leave skills, prompts, rules, and active branches untouched for now so edits
    happen during weekly review or `/cashpw-skill-retro`.
-   Treat the inbox as host-local, because notes stay on this machine until
    weekly review harvests them.

### Content and confirmation

-   Capture only concrete friction or recipes you observed in this session
    rather than speculation, and skip writing if nothing concrete came up.
-   Use the user's arguments when provided; on a bare `/cashpw-note`, reflect on
    the session, propose a short note, and confirm before saving (or say nothing
    concrete came up and skip writing).
-   Leave out secrets, tokens, credentials, full prompt dumps, and personal
    identifiers.

## Choosing kind, target, and session ID

Kind                | When to use
:------------------ | :-------------------------------------------------------
`cli_example`       | Working command, flag, or query recipe worth reusing
`guidance`          | Stale, missing, or unclear skill, rule, or prompt advice
`tone`              | Style, voice, or formatting friction in agent replies
`rewrite_or_prune`  | Bloated, redundant, or low-value instructions to trim
`missing_skill`     | Repeated multi-step workflow with no personal skill yet
`central_skill_gap` | Gap or bug in a shared central skill to verify later

-   Name the affected skill, rule, prompt, or CLI in `--target` (`<= 120` chars;
    for example: `cashpw-edit` for a skill, `writing-style.md` or
    `rules/programming.md` for a rule or prompt, or `jj` for a CLI).
-   Pass the current `Conversation ID` from session context via `--session-id`,
    or omit `--session-id` when unavailable.
-   Write one concrete, actionable observation in the note body (`<= 800`
    chars).

## Saving the note

Run [scripts/append_note.py](scripts/append_note.py), where `{skill_dir}` is the
directory containing this `SKILL.md` (typically
`~/.config/ai/skills/cashpw_note`):

```bash
python3 -S -B {skill_dir}/scripts/append_note.py \
  --state-dir ~/.local/state/ai/self-improve \
  --kind cli_example \
  --target jj \
  --session-id "<conversation-id>" \
  --note-stdin << 'CASHPW_NOTE_EOF'
Use jj diff -r @ to inspect the current working-copy revision without scanning history.
CASHPW_NOTE_EOF
```

Reply in one short line with the saved kind, target, and a brief summary.
