---
name: cashpw-checkpoint
description: >-
  Prunes working memory and scratch files, fixes conflicting notes, and
  recalibrates plans mid-session. Use when pausing between waves, prepping
  before /compact, or when scratch/ grows noisy or rework repeats. Don't use for
  task execution (cashpw-lead), handoffs (handoff), skill retros, or running
  /compact.
---

# Session Checkpoint

Step back mid-session to prune noisy scratch files, resolve conflicting notes,
and recalibrate remaining work before the next slice. Exit immediately with
`HEALTHY` when the session is clean.

## Step 1: Quick Triage & `HEALTHY` Exit

-   **Check live concurrency first**:
    -   Call `manage_subagents(Action="list")` and `manage_task(Action="list")`.
    -   Wait for active writers to finish before touching `scratch/` so edits do
        not race.
    -   Leave files untouched when an active worker is currently writing them or
        a retained idle worker is expected to edit them again (completed wave
        reports from idle workers are safe to archive).
-   **Inspect session surfaces**:
    -   Check `<appDataDir>/brain/<conversation-id>/scratch/` (if present) and
        top-level user artifacts (`<appDataDir>/brain/<conversation-id>/*.md`).
    -   Skip scratch archiving when `scratch/` is absent (or another skill
        manages dedicated tracking files, such as `cashpw-learn`), running
        course-correction only if needed.
    -   Read `scratch/goal.md` and `scratch/state.md` in full (when present),
        and glance at linked `scratch/notes-*.md` and top-level artifact titles
        before judging health.
-   **`HEALTHY` stop-gate**: Reply `HEALTHY` briefly with zero edits and without
    loading `references/deep-audit.md` when all of these hold from Step 1 alone:
    -   `goal.md` (under ~12 KB) and `state.md` (under ~6 KB) are each scannable
        on one screen with no contradictions or stale items.
    -   `scratch/` root holds only current-wave files plus `goal.md`,
        `state.md`, and active notes or ledgers (no completed prior-wave reports
        left behind).
    -   No recurring rework, review misses, doc drift, or upstream shifts are
        visible.
-   **Pick a track**:
    -   **Fast Hygiene Reset** (default, and mandatory right before `/compact`):
        Run inline in the foreground with zero subagents and without loading
        `references/deep-audit.md`.
    -   **Deep Course-Correction**: Load the
        [deep audit guide](references/deep-audit.md) only when recurring
        friction, contradictions, unverified or stale claims, doc drift, or
        upstream shifts appear (or the user asks to step back and rethink).
        -   Run deep audits inline by default; see the
            [deep audit guide](references/deep-audit.md) for opt-in parallel
            critics (never right before `/compact`, because parallel critics
            burn remaining headroom and risk compacting mid-wave).

## Step 2: Split Approval & Strict Boundaries

-   **Auto-apply silently** (no user pause):
    -   Apply pure `scratch/` hygiene directly (see Step 3) and small
        stdlib-only `scratch/` helper scripts once smoke-tested.
    -   Emit a 1-line summary and keep moving.
-   **Propose and wait for approval** (interactive sessions):
    -   Confirm changes to remaining scope, slice order, workflow rules,
        `scratch/` helpers that alter workflow behavior, or top-level
        user-facing artifacts (`<appDataDir>/brain/<conversation-id>/*.md` with
        `ArtifactMetadata`).
    -   In autonomous or headless overseer runs, apply reversible 80/20 plan
        adjustments directly (e.g., reordering slices or deferring cleanup) and
        stage irreversible scope cuts (e.g., dropping a core deliverable or
        changing a public contract) in `scratch/state.md` for the next human
        check-in.
-   **Hard exclusions**:
    -   Keep repo edits, `jj` branch-hopping, CL uploads or submits, and
        Buganizer `issues mutate` writes out of `cashpw-checkpoint` so
        checkpoints stay fast and reversible.
    -   Queue repo follow-ups (such as working-spec updates) as the Next Step or
        in `scratch/state.md` for the active workflow.
    -   Delegate Buganizer task checks and splits to `cashpw-tasks-review` (in
        leaf mode when running inside a subagent) and `cashpw-tasks`.
    -   Keep permanent skill edits out of `cashpw-checkpoint`; log 1-line
        follow-ups in `scratch/state.md` for `cashpw-skill-retro`.

## Step 3: Reversible Reset & Verification

-   **Prepare the archive**:
    -   If a prior parallel audit left
        `scratch/archive/checkpoint-{n}/in-flight.md`, reuse that `{n}`;
        otherwise take the integer max of existing
        `scratch/archive/checkpoint-*` numbers plus 1 (starting at 1).
    -   Create `scratch/archive/checkpoint-{n}/before/` and
        `scratch/archive/checkpoint-{n}/retired/` with `mkdir -p` (plus
        `before/artifacts/` when backing up approved top-level user artifacts so
        basenames cannot collide with `scratch/` files).
-   **Back up every edited file**:
    -   Copy every `scratch/` file slated for edits (`goal.md`, `state.md`,
        touched `scratch/notes-*.md`, edited helpers or ledgers) into `before/`,
        and any approved top-level user artifacts into `before/artifacts/`.
    -   Guard copies (`cp -n` or skip existing targets) so retries reusing `{n}`
        never overwrite pre-edit backups.
-   **Archive cleanly**:
    -   Move completed wave reports (already folded into `state.md`, `goal.md`,
        or user artifacts) and retired duplicate notes into
        `scratch/archive/checkpoint-{n}/retired/` with `mv --update=none-fail`
        (on collision, rename with a distinguishing suffix), reserving `rm`
        strictly for regenerable temp caches (e.g., `__pycache__/`, `.tmp`,
        fetched logs).
    -   Keep a 1-line pointer in `state.md` to each retired wave report (e.g.,
        `- [x] Wave N: <summary> (retired:
        scratch/archive/checkpoint-{n}/retired/<file>.md)`) so post-compaction
        turns can recover archived evidence in one hop while keeping `state.md`
        under ~6 KB.
    -   Keep unconsumed research (still needed by upcoming slices), files
        currently written or reused by active or retained idle workers, files
        linked by unapproved top-level artifacts, and files referenced by active
        scripts or ledgers in place.
    -   Keep active `.md` ledgers and pending drafts (e.g., `loop-ledger.md`,
        `proposed-*.md`), reusable active helpers (`scratch/*.py`,
        `scratch/*.sh`), live state ledgers (e.g., `buganizer_ledger.json`), and
        hidden hook dotfiles (`.checkpoint_nudge_state.json`) in place, while
        archiving one-off query dumps (e.g., `*_results.json`) and superseded
        script versions.
    -   Exclude `scratch/archive/` from routine `scratch/` scans and globs so
        retired snapshots do not enter context automatically, while permitting
        targeted reads of a specific `retired/` file when an active pointer or
        recovery question calls for it.
-   **Consolidate single owners**:
    -   When sources disagree, trust live tool-verified state over `goal.md`,
        `goal.md` over `state.md`, and `state.md` over `<CONTEXT_SUMMARY>`;
        surface irreconcilable scope conflicts to the user before editing plans.
    -   Keep `goal.md` scannable on one screen (under ~12 KB) with the durable
        charter, verbatim user requests (link multi-KB verbatim prompts in
        `scratch/user-request.md` if needed), settled 80/20 cuts, and standing
        constraints.
    -   Keep `state.md` scannable on one screen (under ~6 KB) with the
        underlying `Active Skill / Plan` (never `cashpw-checkpoint`, so
        post-`/compact` recovery resumes the underlying workflow instead of
        looping on checkpoints), live workspace status, 1-line completed log
        (with `retired/` pointers for archived wave reports), active checklist,
        and deferred follow-ups.
    -   A clean full rewrite of `goal.md` or `state.md` is allowed after reading
        the file in full and snapshotting it to `before/`.
    -   Preserve `[PROVEN BY:]` and `[HYPOTHESIS]` provenance tags plus
        `## Deferred / Out of Scope`.
-   **Repair links and resume**:
    -   Update moved paths across active Markdown docs (`goal.md`, `state.md`,
        active `scratch/notes-*.md`, and approved top-level artifacts while
        preserving `ArtifactMetadata` so Jetski UI presentation stays intact);
        leave kept `.py`, `.sh`, and `.json` files untouched because files they
        reference stay in place.
    -   Verify every remaining link resolves on disk.
    -   Remove any `scratch/archive/checkpoint-{n}/in-flight.md` marker once
        verification passes.
    -   Print a compact summary (1 line on silent resets, or a short
        before-and-after recap with Step 1 to resume after course-correction),
        and note when state is ready for `/compact` (or `handoff`).
