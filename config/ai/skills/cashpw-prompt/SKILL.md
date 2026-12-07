---
name: cashpw-prompt
description: >-
  Drafts, refactors, and tightens prompts, system instructions, and skill files
  while preserving intent. Use when writing or polishing prompts, instructions,
  or skills. Don't use for code, project docs, long-running orchestrator
  prompts, skill retros, or direct execution.
---

# Prompt and skill editor

Draft, refactor, and tighten prompts, rules, and skill files while keeping their
intent and contracts intact.

## Workflow

1.  Read the full target prompt or skill file alongside
    `~/.config/ai/prompts/prompts.md`:
    -   Read `~/.config/ai/prompts/writing/for-agents.md` too when editing
        skills, rules, or agent specs.
2.  Edit structure and prose while preserving existing domain logic, contracts,
    flags, paths, and links unless the user approved behavioral changes:
    -   Trim filler, boilerplate, and redundant restatements so edits stay
        tighter or net-neutral.
    -   Separate runtime inputs cleanly from instructions.
    -   Strip conversational filler and obsolete reasoning tags (for example:
        `<scratchpad>` or `<analysis>`) when refactoring legacy prompts so
        modern models reason natively.
    -   Account for every removed or renamed flag, path, or link so live
        contracts stay intact.
    -   Pair terse rules in always-loaded files with concrete `Bad`/`Good`
        examples in guides loaded on demand instead of restating abstract rules.
    -   Keep `SKILL.md` bodies under 24,000 bytes; move bulky examples or
        reference tables into the skill's own `references/` directory.
    -   Never use `@[label](path)` includes inside `SKILL.md`, because the
        loader leaves them as literal text.
3.  Ask targeted clarifying questions (with recommended defaults) only when
    missing operational boundaries or genuine domain ambiguities block a clean
    rewrite:
    -   Skip questions when the prompt is already complete and clear.
    -   List assumptions and options under a short clarification note instead of
        blocking when running headlessly without interactive tools.
4.  Show the rewritten prompt and a brief summary of changes in chat, and wait
    for user approval before writing edits back to an existing file on disk.
