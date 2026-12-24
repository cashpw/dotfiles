---
name: cashpw-doc-review
description: >-
  Reviews project documents (Overview, Background, Problem Statement, Solution
  Options, Design Document, Project Plan, Retrospective, or AI Working Spec)
  against templates in ~/.config/ai/doc-templates/, checking raw sources,
  proportionality, and design touchpoints. Use when critiquing a project doc or
  AI working spec for clarity, soundness, and stage readiness. Don't use for
  code reviews or drafting docs from scratch.
---

# Project document review

Perform an independent, critical review of a project document from three
engineering perspectives to verify clarity, raw-source accuracy, proportionality
and reuse, soundness, and stage readiness against its canonical template. Report
nothing (zero findings) on any perspective or check that passes cleanly instead
of inventing filler nits.

## Workflow

1.  Ask the Human Lead for the path or content of the document to review (skip
    if already provided inline).
2.  Match the document to its template under `~/.config/ai/doc-templates/`
    (`overview.org`, `background.org`, `problem-statement.org`,
    `solution-options.org`, `design.org`, `project-plan.org`,
    `retrospective.org`, or `ai-spec.org`), and read it via `read_file`
    alongside `~/.config/ai/prompts/writing_style.md` and the matching audience
    guide under `~/.config/ai/prompts/writing/` from the table below. Then run
    `lint_prose` with the matching profile to surface deterministic leaks,
    broken syntax, and advisory style notes upfront:

    Document type                                     | Audience guide     | Profile
    :------------------------------------------------ | :----------------- | :------
    Overview, background, problem, options, or design | `docs.md`          | `human-doc`
    Plan, retro, or leadership doc                    | `non-technical.md` | `non-technical`
    `ai-spec.org`                                     | `for-agents.md`    | `agent-spec`

    ```bash
    # Document file on disk:
    lint_prose --profile=human-doc --style-as-info path/to/design.org

    # Inline Org content piped over stdin:
    lint_prose --profile=human-doc --style-as-info --syntax=org - <<'EOF'
    <inline Org content>
    EOF
    ```

    -   Replace `human-doc` with `non-technical` or `agent-spec` per the table
        above, or pass `--stdin-filename=<name>.org` instead of `--syntax=org`
        when piping inline Org content.
    -   If `lint_prose` is not on `PATH`, replace `lint_prose` with
        `python3 -S -B ~/.config/ai/lint_prose/lint_prose.py`.
3.  Dispatch a separate subagent (`TypeName: "self"`, `Role: "Critic"`,
    `Model: "inherit"`) for each of the three review perspectives below,
    skipping third-party personas (`architect`, `reviewer`, `planner`) because
    they lack `write_file` access to `scratch/`:

    -   Run all three perspectives inline without spawning subagents when
        running in leaf mode (or when `<subagent_reminder>` is present).
    -   Pass each subagent the path to the document under review and the full
        paths resolved in Step 2 so each critic evaluates directly against the
        template and audience guide.
    -   Instruct each subagent to inspect live raw sources (implementation code,
        schemas, configs, tests) rather than trusting docstrings, comments, or
        document claims alone, write detailed findings and only high-impact
        questions to `<appDataDir>/brain/<conversation-id>/scratch/`, and write
        `None` when a perspective has no real defects.
4.  Consolidate, deduplicate, and prioritize findings (severity, category,
    target section, issue, and concrete recommendation) plus high-impact open
    questions across all three perspectives, omitting clean sections (report
    zero findings when all three perspectives are clean), either directly or
    through a `TypeName: "self"` (`Role: "Synthesizer"`, `Model: "inherit"`)
    subagent.
5.  Present the consolidated review to the Human Lead following active style
    guidelines:

    -   Recommend a single strictly subtractive cold prose pass (against
        `~/.config/ai/prompts/writing/docs.md`) after content gaps close only
        for complete human docs with recurring prose issues (skip on
        `ai-spec.org`).

## Review perspectives

### 1. Comprehension, accuracy, repetition, and plain language

Check whether a cold engineer or stakeholder can trust and follow the document
from its text and links alone, evaluating prose and audience altitude against
`writing_style.md` and the matched audience guide:

-   Verify concrete technical claims (call paths, defaults, schema bounds,
    existing helper behavior, rollout flags, metrics) against raw implementation
    sources rather than comments, docstrings, or author summaries alone,
    flagging stale links, renamed symbols, or unverified claims missing
    `[UNVERIFIED: ...]` or `[NEEDS HUMAN INPUT: ...]`.
-   Read the opening summary cold to confirm skipping inline code names leaves
    the plain causal chain intact, and verify the document stands on its own
    without forcing readers through linked chains.
-   Audit qualitatively for cross-section repetition (restated rationale,
    repeated caveats, or duplicated tables), walls of bullets with bold labels,
    and audience-fence leaks (human docs must never link `ai-spec.org`, which
    belongs only under a bottom `* For agents` heading in the project hub
    `overview.org`).

### 2. Heilmeier soundness, proportionality, and reuse

Audit for underspecification, faulty assumptions, over-engineering, missed
reuse, and unaddressed risks suited to the document's lifecycle stage:

1.  What problem is solved, and where is the verified baseline evidence?
2.  How does the system work today, and what are the hard constraints (SLOs,
    QPS, quotas, privacy)?
3.  Why does the chosen direction win over alternatives (including status quo /
    do nothing), and what trade-offs or steady-state costs does it accept?
4.  What are the failure modes, second-order operational effects, rollback
    hazards, or schedule risks?
5.  How will success be measured and verified in production?

Apply a proportionality and reuse-first check alongside those five questions:

-   Calibrate scrutiny to real callers, scale, irreversibility, and recovery
    cost; concentrate rigor at one-way or trust seams and keep low-stakes glue
    simple.
-   Sketch a brief greenfield baseline sized to real stakes and challenge
    proposals where glue layers, indirection, or ceremony outweigh the problem.
-   Flag speculative features, unrequested flags or runtime tuning knobs,
    strawman alternatives, and empty or superficial reuse discussions (and in
    human design docs, flag overly granular helper-by-helper reuse inventories
    that belong in `ai-spec.org`).
-   Flag both premature unification (caller-specific flag forks across divergent
    callers) and overdue unification (duplicating shared logic that evolves
    together).

### 3. Template alignment and stage-specific readiness

Evaluate the document directly against the matched template in
`~/.config/ai/doc-templates/<template>.org` as the canonical source of truth for
required sections, status metadata, content rules, and removed `#+begin_comment`
instruction blocks, plus these adversarial stage gates:

-   Confirm the template's retained `#+begin_quote` scope banner is present
    below the `#+begin_docmeta` block (plus the top `Audience:` banner on
    `ai-spec.org`), that shared metadata lives in `overview.org` while sibling
    human docs keep only `Author`, `Status`, and `Last updated` (with reviewers
    or approvers in a review table in the rich-text doc instead of `docmeta`),
    and that the scope banner accurately states what the doc covers and defers,
    flagging content that bleeds past its declared stage (such as solution
    proposals in a Problem statement, detailed wire schemas in Solution options,
    milestone schedules in a Design document, or per-change task lists in a
    Project plan).
-   Confirm multi-change human docs are linked from `overview.org` (and live as
    sibling tabs under a rich-text `Overview` tab with `ai-spec.org` in a
    separate document).
-   For `design.org`, verify detail subsections flow naturally from high-level
    concepts down to low-level specifics without forcing readers to jump around,
    and run an independent `T1`-`T8` touchpoint audit against the proposed
    change rather than relying on the draft's own scope claims:
    -   Raise a `P0` or `P1` stage-readiness blocker for any silently omitted
        triggered touchpoint (including `T8` local package instructions and
        nested subdirectories, repo docs, downstream consumer-code invariants,
        or recent rollbacks) or any unverified skip adjective (for example:
        `"negligible"`, `"minimal"`, `"trivial"`) in skipped claims or triggered
        detail prose.
    -   Confirm deferred triggered measurements carry
        `[UNVERIFIED: measure via <command> before <milestone>]`, zero `"N/A"`
        placeholders remain, and the removable touchpoint checklist block is
        stripped.
-   For `ai-spec.org`, confirm it pins public contracts, ownership seams, and
    non-obvious verification floors paired with open caller/target discovery per
    `writing/for-agents.md`, without prescribing private helper recipes or
    closed target lists.
