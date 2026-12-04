---
name: handoff
description: >-
  Compacts session state, decisions, and next steps into a self-contained
  handoff outside the repo. Use when ending or pausing a session, hitting
  context limits, or transferring work. Don't use for same-session /compact prep
  (cashpw-checkpoint), overseer prompts (cashpw-long-horizon), or CLs and bugs.
---

# Session Handoff

Captures conversation state, decisions, and exact next steps into an
authoritative, self-contained document so a fresh agent can resume work with
zero prior context.

## Core Rules

1.  **Storage Location**:
    -   Save handoffs to private local state at
        `~/.local/state/jetski/handoffs/<slug>-handoff.md` (or
        `~/.local/state/jetski/handoffs/<slug>-handoff/HANDOFF.md` for
        multi-file bundles). Create the directory with
        `mkdir -p -m 0700 ~/.local/state/jetski/handoffs` and set file
        permissions to `0600`.
    -   Keep the `*-handoff.md` filename suffix so `weekly_review` can discover
        handoff files.
    -   Do not write handoffs into CitC workspaces (it pollutes CitC snapshots
        and working copy status) or into another or older session's
        `brain/<old_uuid>/` directory (Jetski's `write_file` ownership check
        blocks cross-session artifact writes).
    -   Always output the resolved full path as a raw inline code snippet (e.g.,
        `~/.local/state/jetski/handoffs/<slug>-handoff.md`), never as a markdown
        link or link text.
2.  **Authority and Independence**: Write self-contained, explicit guidance so
    the incoming agent only needs this document and repository files by default,
    while keeping linked source session and scratch paths available for targeted
    lookup if a needed detail was omitted.
3.  **No Unnecessary Duplication**: Do not copy full files, plans, or diffs.
    Reference existing specs, bugs, and documentation using paths or URLs.
4.  **Capture Nuance and Negative Results**: Explicitly document invalid
    assumptions, failed attempts, and subtle edge cases so future agents do not
    repeat dead ends.
5.  **Argument Tailoring**: If arguments are provided with `/handoff`, treat
    them as the primary focus and goal of the upcoming session.

## Handoff Structure (Core Spine + Modules)

Every handoff must contain the five Core Spine sections, followed by relevant
Contextual Modules based on the nature of the work.

### Mandatory Core Spine

1.  **Workspace & Context Anchor**:
    -   Workspace: `<workspace-or-repo-path>`
    -   Jujutsu State: Active change ID (`@`), commit hash, and parent (`@-`)
    -   Tracking Items: Buganizer bug IDs (`b/...`), Critique CL numbers
        (`cl/...`)
    -   Conversation ID: `<conversation-id>` (source session provenance)
    -   Session Artifact Dir: `<appDataDir>/brain/<conversation-id>/` (read-only
        reference)
    -   Scratch Dir: `<appDataDir>/brain/<conversation-id>/scratch/` (list key
        surviving notes or reports, or `none`)
2.  **Goal & Intent**:
    -   Plain-language explanation of what problem is being solved and why.
3.  **Current State & Progress Accounting**:
    -   Verified changes: Built targets, passing tests, and confirmed behaviors.
    -   In-flight or unverified changes: Incomplete edits, pending runs, or
        known breaks.
4.  **Immediate Next Steps**:
    -   Numbered, prioritized action list. Step 1 must be immediately
        executable.
5.  **Suggested Skills**:
    -   Concrete list of skills the incoming agent should load.

### Contextual Modules (Include as Applicable)

-   **Code & Implementation Module**:
    -   Key architectural seams and modified source files.
    -   Proposed commit breakdown (for atomic Jujutsu or Git changes).
    -   Validation commands (`blaze-for-agents test <targets>`).
-   **Research, Decisions & Options Module**:
    -   Evaluated approaches (e.g., Option 1 vs. Option 2) with explicit
        trade-offs.
    -   Recommended path (favoring an 80/20 balance of simplicity and
        functionality).
    -   Unresolved open questions requiring user decisions.
-   **Runtime & Environment Module**:
    -   Running background processes, Borg jobs, and BNS paths.
    -   Active ports, test servers, or Hotswap configurations.
-   **Multi-File Bundle Manifest**:
    -   Markdown table listing generated companion files, byte sizes, and roles.

## Verification & Output Gate

Before completing the turn, the agent must:

1.  Confirm the file was written to disk using direct inspection.
2.  Check that all referenced file paths exist.
3.  Ensure private permissions on the handoff directory (`chmod 0700` on
    `~/.local/state/jetski/handoffs`) and file (`chmod 0600`).
4.  Output a summary containing:
    -   Full file path: `~/.local/state/jetski/handoffs/<slug>-handoff.md` (raw
        inline code snippet of the resolved full path, never a markdown link or
        link text).
    -   Verified line count and byte size.
    -   Recommended resumption command for the user (e.g.,
        `/cashpw-lead Read ~/.local/state/jetski/handoffs/<slug>-handoff.md`).
