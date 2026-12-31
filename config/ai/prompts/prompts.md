# Writing prompts and skills

Prompts teach by structure as well as content, so every prompt and skill should
embody the style it asks for.

## Tone and structure

-   Write in simple, terse, plain English with a casual tone.
-   Leave out heavy jargon, academic phrasing, invented shorthand, and all-caps
    directives:
    -   Keep precise technical terms where plain paraphrases lose meaning (such
        as API, schema, rollback, or regression test), while cutting idioms and
        consultant-speak.
-   Keep backticks out of ordinary nouns, tools, environments, and status
    numbers inside examples, because cluttered examples teach agents to emit
    backtick soup.
-   Keep each bullet point to one self-contained idea:
    -   Use nested bullets for related sub-rules or caveats.
    -   Packing multiple rules into one bullet causes readers and agents to skim
        and drop trailing requirements.
-   Prefer plain bullets, direct sentences, or short subheadings over walls of
    `"- Label: details"` bullets (bold or unbolded).
-   Optimize for clarity and interpretability over shaving bytes, staying
    cleanly under real platform caps instead of compressing rules into dense
    shorthand.
-   Put triggering conditions ("Use when...", "Don't use for...") in skill
    frontmatter without leaking CLI commands or flags:
    -   Trigger on observable task shapes rather than subjective qualifiers
        (such as `"non-obvious"` or `"routine"`) that let agents rationalize
        skipping a guide.

## Hub-and-spoke layout

-   Keep linear guides and every-run templates inside the hub while the combined
    body stays well below 24,000 bytes, so routine runs avoid an extra read turn
    and skipped second-hop files.
-   Split out only mutually exclusive execution modes, heavy conditional
    branches (such as deep schemas, recovery trees, or reference tables), or
    maintainer internals outside the runtime skill bundle (into `references/` or
    `DESIGN.md`).
-   Link each required spoke inline at the workflow step that triggers it rather
    than only in a footer reference list.
-   Keep spoke navigation flat at one hop (`hub -> spoke`, not
    `hub -> spoke -> nested spoke`):
    -   Open directly jumpable spokes with a one-line pointer back to the parent
        hub.
-   Use one canonical path convention so shared guides resolve on every surface,
    omitting host-only paths in remote or isolated workers.
-   Link spokes in `SKILL.md` or `model_decision` rules with Markdown links or
    bare `@path` pointers instead of `@[label](path)` includes, which expand
    only in `always_on` rules.

## What and why over how

-   Give the agent a clear goal (what) and why it matters (why) so it can handle
    edge cases on its own.
-   Prescribe exact steps (how) only when a specific command, schema, or safety
    boundary requires it.
-   Prefer qualitative criteria and clear mental models over arbitrary numeric
    thresholds or exhaustive edge-case lists that break on unseen inputs:
    -   Avoid abstract length targets (such as `"2-4 pages"` or `"~500 words"`)
        that agents fail to calibrate; concrete structural bounds (such as
        `"a single sentence"` or `"1-3 paragraphs"`) are fine when brevity
        matters.
-   Label non-exhaustive lists as starting points and direct the agent to look
    beyond them, because agents otherwise anchor on only the listed items:
    -   Keep example lists visibly sparse (at most two or three contrasting
        examples), because long catalogs still anchor attention even with a
        disclaimer.
    -   Mark a list explicitly as a closed boundary when the agent must stay
        strictly inside it.
-   Pin one-way public contracts, untouched boundaries, and non-obvious
    verification floors (for example: code generation, golden rebuilds, custom
    linters, or canary gates):
    -   Frame file and test targets as starting floors paired with code search
        and finding affected tests.
    -   Leave private factoring, internal edit order, and catalogs of exported
        symbols out of agent guides and task prompts so instructions stay valid
        as code changes.

## Signal and grounded rules

-   Keep only real gotchas, failure modes, and non-obvious constraints, because
    every line competes for attention in the context window.
-   Cut boilerplate, obvious advice, and redundant restatements.
-   Account for every removed or renamed flag, path, or link so live contracts
    stay intact.
-   Base rules on real observed failures rather than speculation about what
    might go wrong.
-   State the general principle with short, open-ended examples (for example:
    common failure shapes) when a bug or review reveals a gap, rather than
    hardcoding literal variable names, change IDs, or test fixtures.
-   Tell agents to output nothing (or zero findings) when everything is clean,
    rather than inventing low-value nits or filler to look thorough.
-   Replace roleplay personas ("think like a senior engineer") with concrete
    checks and stopping rules for each step.
-   Keep pushback focused on intake, planning, and review instead of always-on
    pushback rules, which make agents argue against settled decisions.
-   Isolate temporary model-adapted crutches (such as offloading broad reads or
    running fresh-context cleanup passes) in top-level session instructions
    rather than scattering them across leaf prompts:
    -   Note the model weakness each crutch covers so it is easy to re-test and
        delete once newer models outgrow it.

## Positive framing over encoding negatives

-   Lead each rule with the positive imperative action up front, followed by the
    condition or why it matters, rather than burying the action after a long
    failure-mode or condition preamble.
-   Default to positive guidance ("do Y" and why it helps) rather than encoding
    negatives ("don't do X"):
    -   Naming an unwanted pattern can reinforce it in context and pile up stale
        bans after isolated failures.
-   Prefer calm conditional boundaries (for example: "skip X when Y" or "leave X
    out unless Y") over blanket bans.
-   Keep an explicit negative when guarding an irreversible action or safety
    boundary (for example: publishing external code-review comments or
    overwriting user files).
-   Keep a model-specific negative only when positive framing failed to stop a
    repeated mistake:
    -   Pair the negative with the exact replacement behavior.
    -   Treat it as temporary scaffolding to revisit and delete once paired
        evals or newer models show it is no longer needed.

## Examples for taste, bullets for mechanics

-   Pair a one-line principle with short `Bad:` and `Good:` examples for taste
    and judgment rules.
-   Use flat bullets for mechanical invariants.
-   Write `Bad:` and `Good:` labels in plain ASCII without bolding or emoji:
    -   Use labeled paired lines (`- Bad: ...` and `- Good: ...`) for sentence
        or paragraph contrasts.
    -   Use subheadings with fenced blocks for multi-line code or document
        excerpts.
-   Reserve compact Markdown tables strictly for short one-line phrase or cut
    swaps where every cell fits cleanly on one line without wrapping or `<br>`.

### Example: plain paired contrast

-   Bad: "Do not dump raw findings and do not add needless commentary when
    everything passes."
-   Good: "Report only concrete defects with their file paths; output zero
    findings when everything passes."

### Example: compact phrase swap table

Avoid       | Use
:---------- | :-------
leverage    | use
streamline  | simplify
in order to | to
