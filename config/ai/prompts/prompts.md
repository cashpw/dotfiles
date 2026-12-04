<prompts>

-   **Tone & Style Leakage**: Prompt language leaks directly into how the agent
    writes and reasons.
    -   Write prompts and skills in simple, terse, plain English with a casual
        tone, keeping formatting clean without heavy jargon, academic phrasing,
        or ALL-CAPS directives (`ALWAYS`, `NEVER`, `MUST`).
    -   Keep backticks out of ordinary nouns, tools, environments, and status
        numbers inside prompt examples; cluttered example formatting teaches
        agents to emit backtick soup.
-   **One Idea Per Bullet**: Keep each bullet point to one self-contained idea,
    splitting multi-part rules into nested sub-bullets. Packing multiple rules
    or clauses into a single bullet causes readers and agents to satisfice when
    reading through and drop trailing requirements.
-   **What and Why Over How**:
    -   Give the agent a clear goal (*what*) and why it matters (*why*) so it
        can handle edge cases on its own.
    -   Prescribe *how* only when an exact command, schema, or safety boundary
        is required.
-   **Minimum Verification Floor Over Closed Checklists**:
    -   Pin one-way public contracts, untouched boundaries, and non-obvious
        verification floors (codegen, golden rebuilds, custom linters, canary
        gates), framing file and test targets as starting floors paired with
        affected-caller discovery (`cs`, `test-selector`).
    -   Leave private factoring, internal edit order, and exported-symbol
        catalogs out of `AGENTS.md` and task prompts so instructions adapt
        cleanly to `HEAD`.
-   **80/20 Signal Over Noise**: Every line competes for attention in the
    context window.
    -   Keep real gotchas, failure modes, and non-obvious constraints.
    -   Cut boilerplate, obvious advice, and redundant restatements.
-   **Qualitative Over Brittle**: Prefer qualitative criteria and clear mental
    models over arbitrary numeric thresholds or exhaustive edge-case lists that
    break on unseen inputs.
-   **Generalize From Incidents**: When a bug or review reveals a gap, state the
    general principle and give 1 to 2 short, open-ended examples (`e.g.`) rather
    than hardcoding literal variable names, CL numbers, or test fixtures.
-   **Positive Behavior Over Reactive Bans**:
    -   Frame guidance around the desired behavior ("do Y") and why it helps
        rather than accumulating reactive prohibitions ("don't do X") after an
        isolated failure.
    -   Prefer calm conditional boundaries ("skip X when Y" or "leave X out
        unless Y") over blanket bans, reserving hard stops for irreversible
        mutations or safety boundaries (e.g., publishing external Critique
        comments or overwriting user files).
-   **Progressive Disclosure**: Keep top-level prompts and skill bodies lean.
    -   Put triggering conditions ("Use when...", "Don't use for...") in skill
        frontmatter without leaking CLI commands or flags.
    -   Move deep schemas and reference tables into separate files loaded only
        when needed.
-   **Silence-First Discipline**: Tell agents to output nothing (or zero
    findings) when everything is clean, rather than inventing low-value nits or
    filler to look thorough.
-   **Experience Before Theory**: Base prompt and skill rules on real observed
    failures, not speculation about what might go wrong.

</prompts>
