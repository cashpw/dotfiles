---
name: cashpw-note
description: >-
  Captures a short self-improvement note in a local inbox for weekly review.
  Use when saving a useful CLI recipe, stale guidance, tone mismatch, or
  repeated workflow gap observed in this session. Don't use for editing
  repository skills or prompts directly, filing Buganizer issues, or running a
  full skill retrospective (use cashpw-skill-retro).
disable-model-invocation: true
---

# Self-Improvement Note

Append one concrete improvement note from this session to the local inbox at
`~/.local/state/jetski/self-improve/notes.jsonl` so weekly review can surface
recurring patterns without interrupting the current task.

## Ground Rules

-   **Keep writes outside CitC**: CitC workspaces are world-readable and keep
    deleted files in `.snapshot/` history, so write notes only to the local
    inbox.
-   **Defer repo edits**: Leave skills, prompts, rules, and active CLs untouched
    for now so changes happen during weekly review or `/cashpw-skill-retro`.
-   **Stick to observed evidence**: Capture something you actually hit in this
    session rather than speculation, and skip writing if nothing concrete came
    up.
-   **Handle bare `/cashpw-note`**: Use the user's arguments when provided. On a
    bare `/cashpw-note`, reflect on the session, propose a short note, and
    confirm before saving (or say nothing concrete came up and skip writing).
-   **Keep sensitive data out**: Omit secrets, tokens, credentials, full prompt
    dumps, and personal identifiers.
-   **Local inbox scope**: The inbox is host-local, so notes stay on this
    machine until weekly review harvests them.

## Choosing Kind, Target, and Session ID

Kind                | When to use
:------------------ | :-------------------------------------------------------
`cli_example`       | Working command, flag, or query recipe worth reusing
`guidance`          | Stale, missing, or unclear skill, rule, or prompt advice
`tone`              | Style, voice, or formatting friction in agent replies
`rewrite_or_prune`  | Bloated, redundant, or low-value instructions to trim
`missing_skill`     | Repeated multi-step workflow with no personal skill yet
`central_skill_gap` | Gap or bug in a shared central skill to verify later

-   **Target** (`<= 120` chars): Name the affected skill, rule, prompt, or CLI
    (e.g., `cashpw-sync` for a skill, `writing-style.md` or `rules/jj.md` for a
    rule or prompt, or `critique` for a CLI).
-   **Session ID**: Pass the current `Conversation ID` from session context via
    `--session-id`, or omit `--session-id` if unavailable.
-   **Note** (`<= 800` chars): Keep it to one concrete, actionable observation.

## Saving the Note

Run [scripts/append_note.py](scripts/append_note.py), where `{skill_dir}` is the
directory containing this `SKILL.md` (typically
`~/.config/ai/skills/cashpw_note`):

```bash
python3 -S -B {skill_dir}/scripts/append_note.py \
  --kind cli_example \
  --target critique \
  --session-id "<conversation-id>" \
  --note-stdin << 'CASHPW_NOTE_EOF'
Use critique readonly view --cl=<id> to inspect a CL without opening a browser.
CASHPW_NOTE_EOF
```

Reply in one short line with the saved kind, target, and a brief summary.
