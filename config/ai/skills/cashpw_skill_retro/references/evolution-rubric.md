# Skill Evolution & Destination Rubric

Use this rubric during Step 3 of `SKILL.md` to filter transcript noise, choose
between simplifying prose versus extracting files or splitting skills, and keep
healthy skills untouched. Omit any section that has no matching evidence.

## Prevalence & Stop Gates

-   **Require cross-session recurrence or verified defects**: Propose an edit
    only when the same failure, user correction, or toil pattern recurs across
    independent root session trees, or when one session exposes a deterministic
    defect you verified directly in the current file (e.g., a renamed flag,
    stale step number, or broken path).
-   **Exclude transient infrastructure failures**: Ignore model quota limits,
    stream drops, and temporary backend timeouts when scoring skill health
    because prompt changes cannot fix upstream availability.
-   **Stop at `HEALTHY` when clean**: Return `HEALTHY` with zero edits whenever
    recent runs complete without recurring steering, deterministic bugs, or
    unnecessary context churn, so recurring retrospectives do not gradually
    inflate working skills.

## Positive-Source Surgery & Simplification

-   **Fix or delete the root instruction first**: Check `SKILL.md`,
    `references/`, `GEMINI.md`, and `~/.config/ai/prompts/` before proposing a
    new guardrail, because unwanted agent behavior is often caused by an older
    `"do X"` line that should be updated or deleted rather than contradicted by
    a stacked prohibition.
-   **Frame guidance as positive actions with `why`**: Rewrite reactive bans
    into direct instructions paired with `because`, `so`, or `to prevent` (e.g.,
    "Stage commit messages in `mktemp` outside the workspace so temporary files
    do not persist in CitC history"), reserving hard stops for irreversible
    external mutations or overwriting user work.
-   **Generalize from concrete incidents**: State the underlying principle with
    one or two brief `e.g.` examples instead of hardcoding literal CL numbers,
    bug IDs, or one-off file paths from a single session.
-   **Prune dead branches with explicit flag accounting**: Delete obsolete
    branches, redundant restatements, and filler that never fire across clean or
    steered runs, while listing every retired flag, path, or link in the user
    proposal so live operational contracts are never dropped silently.
-   **Split multi-clause bullets**: Break packed bullets into single-idea
    sub-bullets whenever transcripts show agents completing the opening clause
    and skipping trailing conditions.

## Destination Routing Matrix

Route each validated improvement to the lightest surface that solves the root
cause:

-   **Core `SKILL.md` body**: Keep trigger boundaries, execution-track routing,
    primary workflow steps, and high-frequency gotchas in `SKILL.md` so one read
    keeps the core loop in working memory without mid-session re-reads.
-   **Progressive-disclosure `references/*.md`**: Move detailed audit rubrics,
    protocol schemas, or conditional sub-workflows (e.g., multi-CL stack
    handling or comment triage) into focused `references/*.md` files loaded only
    when that condition triggers, moving every live flag, recipe, and link
    cleanly without silent loss.
-   **Deterministic `scripts/` helpers**: Extract repeated shell pipelines, JSON
    filtering, or SQLite/VCS inspection into a tested script under `scripts/`
    when agents repeatedly spend turns hand-rolling parsers or debugging command
    quoting.
-   **Existing bundled assets**: Surface the link prominently in `SKILL.md` when
    agents hand-roll logic already covered by an existing `scripts/` or
    `references/` file, or delete the bundled file if its workflow is retired.
-   **Shared `~/.config/ai/prompts/` guidelines**: Move commit, bug, review, or
    style rules shared across multiple `cashpw-*` skills into the canonical
    prompt file and link to it instead of maintaining parallel copies.

## Execution Tracks vs. Skill Splitting vs. New Sibling Skills

-   **Add execution tracks when runs share one rubric**: Introduce lightweight
    tracks (e.g., `Leaf Mode`, `Fast Path`, and `Standard`) inside the same
    skill when invocations share the same domain invariants and differ only in
    subagent fan-out or verification depth.
-   **Split a skill only when all four independence checks hold**:
    -   **Distinct triggers**: User prompts separate naturally into
        non-ambiguous `"Use when"` intents.
    -   **Disjoint steps and helpers**: Typical sessions execute one half of the
        workflow while leaving the other half's steps, references, and scripts
        untouched.
    -   **Standalone value**: Each resulting skill completes a coherent user job
        end-to-end without requiring callers to load both skills together.
    -   **Clean negative boundary**: Each skill can name the other in
        `"Don't use for"` without fragmenting a single CLI or tool into
        micro-skills.
-   **Propose a new sibling skill for unserved adjacent workflows**: Recommend a
    new standalone skill (with candidate name, trigger boundaries, and cited
    sessions) when multiple transcripts show the user manually steering a
    repeatable multi-step workflow before or after the audited skill.
