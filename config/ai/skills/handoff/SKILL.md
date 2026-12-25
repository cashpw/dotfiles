---
name: handoff
description: >-
  Compacts session state, decisions, and next steps into a self-contained
  handoff outside the repo. Use when ending or pausing a session, hitting
  context limits, or transferring work. Don't use for same-session /compact
  prep, long-running orchestrator prompts, or pull requests and issues.
disable-model-invocation: true
---

# Session handoff

Write a self-contained handoff so a fresh agent resumes with zero prior context.
Treat `/handoff` arguments as the upcoming focus.

## Storage, permissions, and authority

-   Save to `~/.local/state/ai/handoffs/<slug>-handoff.md` (bundles link
    companion files under `~/.local/state/ai/handoffs/<slug>-handoff/`),
    creating the dir with `mkdir -p -m 0700 ~/.local/state/ai/handoffs` and
    setting file mode `0600`.
-   Keep the `*-handoff.md` suffix at the handoffs root so discovery tools find
    single files and bundles.
-   Keep handoffs out of repo working trees and other or older sessions'
    `brain/<old_uuid>/` dirs (`write_file` blocks cross-session writes).
-   Link specs, issues, and scratch files instead of pasting full files or
    diffs; log dead ends, failed attempts, and subtle edge cases explicitly.

## Structure

Include all five core sections plus only relevant contextual notes:

1.  Workspace and provenance: repo path, VCS change or branch (`@`), commit
    hash, parent (`@-`), issue or PR links, conversation ID, artifact dir
    (`<appDataDir>/brain/<conversation-id>/`), and key `scratch/` files (`none`
    if none).
2.  Goal and intent: plain-language problem and why it matters.
3.  Current state: verified builds, tests, and behaviors vs. in-flight work and
    known breaks.
4.  Immediate next steps: numbered, prioritized list with an executable Step 1.
5.  Suggested skills: concrete skills to load.

Contextual notes (as needed): code seams, files, commit split, and validation
commands; evaluated options, trade-offs, and open questions; dead ends and
failed attempts; running services, ports, and remote jobs; bundle manifest
table.

## Verification and output gate

1.  Verify the handoff file and every referenced path exist on disk.
2.  Confirm permissions on `~/.local/state/ai/handoffs` (`0700`) and the file
    (`0600`).
3.  Output the resolved full path as raw inline code
    (`<resolved-$HOME>/.local/state/ai/handoffs/<slug>-handoff.md`, never a
    Markdown link), verified line count and byte size, and a resumption command
    (`/cashpw-lead Read <full-path>`).
