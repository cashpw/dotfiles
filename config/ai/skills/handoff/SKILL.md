---
name: handoff
description: >-
  Compacts session state, decisions, and next steps into a self-contained
  handoff outside the repo. Use when ending or pausing a session, hitting
  context limits, or transferring work. Don't use for same-session /compact prep
  (cashpw-checkpoint), long-running orchestrator prompts, or pull requests and
  issues.
---

# Session handoff

Capture conversation state, decisions, and exact next steps into an
authoritative, self-contained document so a fresh agent can resume work with
zero prior context.

## Core rules

### Storage and permissions

-   Save handoffs to private local state at
    `~/.local/state/ai/handoffs/<slug>-handoff.md` (for multi-file bundles, keep
    the primary entry point at `<slug>-handoff.md` and link companion files
    under `~/.local/state/ai/handoffs/<slug>-handoff/`), creating the directory
    with `mkdir -p -m 0700 ~/.local/state/ai/handoffs` and setting file
    permissions to `0600`.
-   Keep the `*-handoff.md` filename suffix at the handoffs root so handoff
    discovery tools find both single-file handoffs and multi-file bundles
    automatically.
-   Keep handoffs out of repository working trees to avoid polluting working
    copy status, and out of another or older session's `brain/<old_uuid>/`
    directory (where `write_file` ownership checks block cross-session artifact
    writes).
-   Output the resolved full path as a raw inline code snippet (for example:
    `/home/<user>/.local/state/ai/handoffs/<slug>-handoff.md`), never as a
    Markdown link or link text.

### Authority, brevity, and tailoring

-   Write self-contained, explicit guidance so the incoming agent needs only
    this document and repository files by default, while keeping linked source
    session and scratch paths available for targeted lookup when a detail was
    omitted.
-   Reference existing specs, issues, and documentation using paths or URLs
    instead of copying full files, plans, or diffs.
-   Document invalid assumptions, failed attempts, and subtle edge cases
    explicitly so future agents do not repeat dead ends.
-   Treat any arguments supplied with `/handoff` as the primary focus and goal
    of the upcoming session.

## Handoff structure

Include all five required core sections, followed by whichever contextual
modules fit the work.

### Required core spine

#### 1. Workspace and context anchor

Record repository and tracking context:

-   Workspace: `<workspace-or-repo-path>`
-   VCS state: active change ID or branch (`@`), commit hash, and parent (`@-`)
-   Tracking items: issue IDs, pull requests, or tracking links

Record source session provenance:

-   Conversation ID: `<conversation-id>`
-   Session artifact dir: `<appDataDir>/brain/<conversation-id>/` (read-only
    reference)
-   Scratch dir: `<appDataDir>/brain/<conversation-id>/scratch/` (key surviving
    notes or reports, or `none`)

#### 2. Goal and intent

-   Explain in plain language what problem this work solves and why.

#### 3. Current state and progress accounting

-   Verified changes: built targets, passing tests, and confirmed behaviors.
-   In-flight or unverified changes: incomplete edits, pending runs, or known
    breaks.

#### 4. Immediate next steps

-   Write a numbered, prioritized action list whose Step 1 is immediately
    executable.

#### 5. Suggested skills

-   List the concrete skills the incoming agent should load.

### Contextual modules

#### Code and implementation

-   Key architectural seams and modified source files.
-   Proposed commit breakdown for atomic Jujutsu or Git changes.
-   Validation commands (tests, builds, and linters).

#### Research, decisions, and options

-   Evaluated approaches (for example: Option 1 vs. Option 2) with explicit
    trade-offs.
-   Recommended path favoring an 80/20 balance of simplicity and functionality.
-   Unresolved open questions requiring user decisions.

#### Runtime and environment

-   Running background processes, services, or remote jobs.
-   Active ports, test servers, or local development configurations.

#### Multi-file bundle manifest

-   Markdown table listing generated companion files, byte sizes, and roles.

## Verification and output gate

Complete all four checks before ending the turn:

1.  Confirm the handoff file exists on disk via direct inspection.
2.  Verify every referenced file path exists.
3.  Confirm private permissions on `~/.local/state/ai/handoffs` (`chmod 0700`)
    and the handoff file (`chmod 0600`).
4.  Output a summary containing:
    -   Resolved full file path as a raw inline code snippet
        (`/home/<user>/.local/state/ai/handoffs/<slug>-handoff.md`), never a
        Markdown link or link text.
    -   Verified line count and byte size.
    -   Recommended resumption command for the user (for example: `/cashpw-lead
        Read /home/<user>/.local/state/ai/handoffs/<slug>-handoff.md`).
