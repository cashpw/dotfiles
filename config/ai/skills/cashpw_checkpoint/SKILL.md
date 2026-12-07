---
name: cashpw-checkpoint
description: >-
  Prunes working memory and scratch files, fixes conflicting notes, and
  recalibrates plans mid-session. Use when pausing between waves, prepping
  before /compact, or when scratch/ grows noisy or rework repeats. Don't use for
  task execution (cashpw-lead), handoffs (handoff), skill retros
  (cashpw-skill-retro), or running /compact.
---

# Session checkpoint

Step back mid-session to prune noisy scratch files, resolve conflicting notes,
and recalibrate remaining work before the next slice. Exit immediately with
`HEALTHY` when the session is clean.

## Step 1: quick triage and `HEALTHY` exit

### Concurrency check

-   Call `manage_subagents(Action="list")` and `manage_task(Action="list")`
    first.
-   Wait for active writers to finish before touching `scratch/` so edits do not
    race.
-   Leave files untouched whenever an active worker is writing them or a
    retained idle worker is expected to edit them again (completed wave reports
    from idle workers are safe to archive).

### Session surfaces

-   Inspect `<appDataDir>/brain/<conversation-id>/scratch/` (when present) and
    top-level user artifacts (`<appDataDir>/brain/<conversation-id>/*.md`).
-   Skip scratch archiving when `scratch/` is absent or another skill manages
    dedicated tracking files (such as `cashpw-learn`), running course-correction
    only if needed.
-   Read `scratch/goal.md` and `scratch/state.md` in full (when present), and
    glance at linked `scratch/notes-*.md` and top-level artifact titles before
    judging health.

### `HEALTHY` stop-gate

Reply `HEALTHY` briefly with zero edits and without loading
`references/deep-audit.md` when all of these hold from Step 1 alone:

-   `goal.md` (under ~12 KB) and `state.md` (under ~6 KB) are each scannable on
    one screen with no contradictions or stale items.
-   `scratch/` root holds only current-wave files plus `goal.md`, `state.md`,
    and active notes or ledgers (no completed prior-wave reports left behind).
-   No recurring rework, review misses, doc drift, or upstream shifts are
    visible.

### Track selection

-   Run a fast hygiene reset (default, and mandatory right before `/compact`)
    inline in the foreground with zero subagents and without loading
    `references/deep-audit.md`.
-   Load the [deep audit guide](references/deep-audit.md) for a deep
    course-correction only when recurring friction, contradictions, unverified
    or stale claims, doc drift, or upstream shifts appear (or the user asks to
    step back and rethink):
    -   Run deep audits inline by default. Use opt-in parallel critics from the
        [deep audit guide](references/deep-audit.md) only when headroom permits,
        and never right before `/compact` (parallel critics burn remaining
        headroom and risk compacting mid-wave).

## Step 2: split approval and strict boundaries

### Silent auto-apply

-   Apply pure `scratch/` hygiene directly (see Step 3) and small stdlib-only
    `scratch/` helper scripts once smoke-tested without pausing for approval.
-   Emit a 1-line summary and keep moving.

### Approval gates

-   Propose and wait for approval in interactive sessions before changing
    remaining scope, slice order, workflow rules, `scratch/` helpers that alter
    workflow behavior, or top-level user-facing artifacts
    (`<appDataDir>/brain/<conversation-id>/*.md` with `ArtifactMetadata`).
-   Apply reversible 80/20 plan adjustments directly (such as reordering slices
    or deferring cleanup) in autonomous or headless runs, while staging
    irreversible scope cuts (such as dropping a core deliverable or changing a
    public contract) in `scratch/state.md` for the next human check-in.

### Hard exclusions

-   Keep repository edits, VCS branch-hopping, code-review uploads or submits,
    and external issue-tracker mutations out of `cashpw-checkpoint` so
    checkpoints stay fast and reversible.
-   Queue repo follow-ups (such as working-spec updates) as the Next Step or in
    `scratch/state.md` for the active workflow.
-   Delegate issue-tracker task checks and splits to dedicated task-review or
    task-planning skills (when installed; in leaf mode when running inside a
    subagent).
-   Keep permanent skill edits out of `cashpw-checkpoint`, and log 1-line
    follow-ups in `scratch/state.md` for `cashpw-skill-retro`.

## Step 3: reversible reset and verification

### Archive preparation and backups

-   Pick `{n}` by reusing the existing number when
    `scratch/archive/checkpoint-{n}/in-flight.md` is present, or incrementing
    the highest existing `scratch/archive/checkpoint-*` number (starting at 1).
-   Create `scratch/archive/checkpoint-{n}/before/` and
    `scratch/archive/checkpoint-{n}/retired/` with `mkdir -p`, adding
    `before/artifacts/` when backing up approved top-level user artifacts so
    basenames cannot collide with `scratch/` files.
-   Copy every `scratch/` file slated for edits (`goal.md`, `state.md`, touched
    `scratch/notes-*.md`, edited helpers or ledgers) into `before/`, and any
    approved top-level user artifacts into `before/artifacts/`.
-   Guard copies with `cp -n` (or skip existing targets) so retries reusing
    `{n}` never overwrite pre-edit backups.

### Archiving retired files

Move retired files cleanly while leaving active inputs in place:

-   Move completed wave reports (already folded into `state.md`, `goal.md`, or
    user artifacts) and retired duplicate notes into
    `scratch/archive/checkpoint-{n}/retired/` with `mv --update=none-fail` (on
    collision, rename with a distinguishing suffix), reserving `rm` strictly for
    regenerable temp caches (for example: `__pycache__/`, `.tmp`, fetched logs).
-   Record a 1-line pointer in `state.md` to each retired wave report (for
    example: `- [x] Wave N: <summary> (retired:
    scratch/archive/checkpoint-{n}/retired/<file>.md)`) so post-compaction turns
    can recover archived evidence in one hop while keeping `state.md` under ~6
    KB.
-   Keep active inputs, ledgers, and reusable tooling in place:
    -   Unconsumed research for upcoming slices, files written or reused by
        active or retained idle workers, and files linked by unapproved
        top-level artifacts or active scripts.
    -   Active `.md` ledgers and pending drafts (`loop-ledger.md`,
        `proposed-*.md`), reusable helpers (`scratch/*.py`, `scratch/*.sh`),
        live state ledgers (`state_ledger.json`), and hidden hook state
        dotfiles.
-   Archive one-off query dumps (for example: `*_results.json`) and superseded
    script versions into `scratch/archive/checkpoint-{n}/retired/`.
-   Exclude `scratch/archive/` from routine `scratch/` scans and globs so
    retired snapshots stay out of context automatically, while permitting
    targeted reads of a specific `retired/` file when an active pointer or
    recovery question calls for it.

### Consolidating single owners

-   Resolve disagreements by trusting live state verified by tools over
    `goal.md`, `goal.md` over `state.md`, and `state.md` over the compaction
    summary, and surface irreconcilable scope conflicts to the user before
    editing plans.
-   Keep `goal.md` scannable on one screen (under ~12 KB) with the durable
    charter, verbatim user requests (link multi-KB verbatim prompts in
    `scratch/user-request.md` if needed), settled 80/20 cuts, and standing
    constraints.
-   Keep `state.md` scannable on one screen (under ~6 KB) with the underlying
    `Active Skill / Plan` (never `cashpw-checkpoint`, so post-`/compact`
    recovery resumes the underlying workflow instead of looping on checkpoints),
    live workspace status, 1-line completed log (with `retired/` pointers for
    archived wave reports), active checklist, and deferred follow-ups.
-   Rewrite `goal.md` or `state.md` cleanly from scratch only after reading the
    file in full and snapshotting it to `before/`, preserving `[PROVEN BY:]` and
    `[HYPOTHESIS]` provenance tags plus `## Deferred / Out of Scope`.

### Link repair and resume

-   Update moved paths across active Markdown docs (`goal.md`, `state.md`,
    active `scratch/notes-*.md`, and approved top-level artifacts while
    preserving `ArtifactMetadata` so UI presentation stays intact), leaving kept
    `.py`, `.sh`, and `.json` files untouched because files they reference stay
    in place.
-   Verify every remaining link resolves on disk, and remove any
    `scratch/archive/checkpoint-{n}/in-flight.md` marker once verification
    passes.
-   Print a compact summary (1 line on silent resets, or a short
    before-and-after recap with Step 1 to resume after course-correction), and
    note when state is ready for `/compact` or `handoff`.
