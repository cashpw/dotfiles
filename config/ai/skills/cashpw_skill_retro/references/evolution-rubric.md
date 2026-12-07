# Skill evolution and destination rubric

Use this rubric during Step 3 of `SKILL.md` to filter transcript noise, choose
between simplifying prose versus extracting files or splitting skills, and keep
healthy skills untouched. Omit any section that has no matching evidence.

## Prevalence and stop gates

-   Propose an edit only when the same failure, user correction, or toil pattern
    recurs across independent root session trees, or when one session exposes a
    deterministic defect verified directly in the current file (for example: a
    renamed flag, stale step number, or broken path).
-   Ignore transient infrastructure failures such as model quota limits, stream
    drops, and temporary backend timeouts when scoring skill health, because
    prompt changes cannot fix upstream availability.
-   Return `HEALTHY` with zero edits whenever recent runs complete without
    recurring steering, deterministic bugs, or unnecessary context churn so
    recurring retrospectives do not gradually inflate working skills.

## Root-cause edits and simplification

Fix the source directly:

-   Check `SKILL.md`, `references/`, `GEMINI.md`, and shared prompt guides
    (`prompts/`) before proposing a new guardrail, because unwanted agent
    behavior is often caused by an older `"do X"` line that should be updated or
    deleted rather than contradicted by a stacked prohibition.
-   Frame guidance as direct positive actions paired with `because`, `so`, or
    `to prevent` (for example: "Stage commit messages in `mktemp` outside the
    workspace so temporary files do not persist in VCS history"), reserving hard
    stops for irreversible external mutations or overwriting user work.
-   State the underlying principle with one or two brief examples instead of
    hardcoding literal commit or change IDs, bug IDs, or one-off file paths from
    a single session.

Keep instructions lean and scannable:

-   Delete dead branches, redundant restatements, and filler that never fire
    across clean or steered runs, listing every retired flag, path, or link in
    the user proposal so live operational contracts are never dropped silently.
-   Split multi-clause bullets into single-idea sub-bullets whenever transcripts
    show agents completing the opening clause and skipping trailing conditions.

## Destination routing

Route each validated improvement to the lightest surface that solves the root
cause.

### Inside the audited skill

-   Keep trigger boundaries, routing across execution tracks, primary workflow
    steps, and high-frequency gotchas in `SKILL.md` so one read keeps the core
    loop in working memory without mid-session re-reads.
-   Move detailed audit rubrics, protocol schemas, or conditional sub-workflows
    (for example: multi-commit stack handling or comment triage) into focused
    `references/*.md` files loaded only when that condition triggers, preserving
    every live flag, recipe, and link cleanly.
-   Extract repeated shell pipelines, JSON filtering, or SQLite and VCS
    inspection into a tested script under `scripts/` when agents repeatedly
    spend turns hand-rolling parsers or debugging command quoting.
-   Surface the link prominently in `SKILL.md` when agents hand-roll logic
    already covered by an existing `scripts/` or `references/` file, or delete
    the bundled file when its workflow is retired.

### Shared across skills

-   Move commit, bug, review, or style rules shared across multiple `cashpw-*`
    skills into the canonical prompt guide under `prompts/` and link to it
    instead of maintaining parallel copies.

## Execution tracks vs. skill splitting vs. new sibling skills

-   Add lightweight execution tracks (for example: `Leaf Mode`, `Fast Path`, and
    `Standard`) inside the same skill when invocations share the same domain
    invariants and differ only in subagent fan-out or verification depth.
-   Split a skill only when all four independence checks hold:
    -   User prompts separate naturally into non-ambiguous `"Use when"` intents.
    -   Typical sessions execute one half of the workflow while leaving the
        other half's steps, references, and scripts untouched.
    -   Each resulting skill completes a coherent user job end-to-end without
        requiring callers to load both skills together.
    -   Each skill can name the other in `"Don't use for"` without fragmenting a
        single CLI or tool into micro-skills.
-   Recommend a new standalone sibling skill (with candidate name, trigger
    boundaries, and cited sessions) when multiple transcripts show the user
    manually steering a repeatable multi-step workflow before or after the
    audited skill.
