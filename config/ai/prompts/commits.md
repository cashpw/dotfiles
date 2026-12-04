<commits>

## Template & Examples

-   Read
    `~/.config/ai/prompts/references/commit-template-and-examples.md` (when present) before drafting or revising a commit
    description.
-   Skip loading template examples when only verifying or auditing rules.

## Altitude & Tone

-   **Two-reader lens**: Write for both the cold teammate reviewing the CL today
    and the oncall engineer running `g4 describe` during an outage two years
    from now. Describe logical changes relative to the CL base (`p4base` or
    `DIFFBASE`) rather than earlier snapshots of the same CL.
-   **Top-line**:
    -   Write a single concise plain-text sentence with no backticks and no
        trailing period describing what changed, leaving out why (submit queues,
        `g4 describe`, and email subjects render line 1 as plain text).
    -   Make the line self-contained so a reader scanning a submit queue
        understands the main change without opening the diff.
    -   Prefer plain-English concepts over raw CamelCase class or proto names
        when clearer (e.g.,
        `"Populate retry budgets and backoff limits in the router"`), reserving
        exact field or flag names for disambiguating targeted single-field
        changes.
    -   Prefix behavior-preserving prep commits with `Pre-factor:` or
        `Refactor:` so reviewers know upfront that runtime behavior stays
        unchanged.
    -   Add `(k/n)` stack prefixes (e.g., `(1/3) Pre-factor: ...`) only when
        authoring or updating a multi-CL stack; omit them on single-CL changes.
-   **Body**:
    -   Keep the description to the top-line (and references) alone when the
        change is obvious from the top-line and linked human-facing design doc
        (such as single-concern feature CLs, single-field additions, focused
        renames, or one-line fixes), leaving out the body.
    -   When a body adds value, prefer a 1-to-2 sentence plain-English summary
        or a short flat bulleted list with no nesting.
    -   Lead with plain roles (e.g., `"when segment lane scoring is enabled"`),
        admitting backticked code identifiers only for copy-paste tokens,
        pairwise disambiguation (`VoiceGuidanceOptions` vs. `GuidanceOptions`),
        or 1 to 2 key public boundary anchors; keep prose free of backtick
        chains.
    -   Leave systems (Spanner, Envoy), environments (prod, staging), HTTP
        codes, b/, cl/, and go/ refs, `<summary>`, and `TESTED=` unbackticked;
        translate C++ templates (`std::optional<...>`) to plain English or
        backtick literal syntax so `g3mark` under `MARKDOWN=true` does not strip
        angle brackets.
    -   Keep only bullets that add incremental value beyond the top-line and
        earlier bullets, merging overlaps and cutting restatements.
    -   Lead with the primary contract or behavior change rather than internal
        plumbing, omitting experiment flag names, internal helper mechanics,
        self-evident invariants, and `"Changes made:"` diff inventories of files
        or functions already visible in Critique.
    -   Include build or test updates in the body only when they are the primary
        objective, leaving out incidental prerequisites (`BUILD` visibility,
        target dependencies, imports) and routine test additions.
-   **Rationale**: Include an optional unheaded rationale paragraph only when
    motivation, the problem solved, or non-obvious trade-offs are unclear from
    the diff and not already covered by linked human-facing design docs.
-   **Verification**:
    -   Reserve an optional unheaded line (e.g., `Verified: ...`) right above
        references for cross-service or runtime evidence beyond standard unit
        tests and presubmits (such as staging runs, integration tests,
        difftests, or screenshots) so reviewers can approve safely.
    -   Record only checks actually observed against the final code state (in
        both `Verified:` and `TESTED=`), leaving unrun checks unstated.
-   **Voice & Acronyms**:
    -   Write in direct, active voice without throat-clearing or abstract
        framing (`"Add foo"` instead of `"This CL modifies..."` or `"Analyzing
        how X is handled across A, B, and C is necessary to determine..."`), and
        drop chat-session labels (`Option B`, `Phase 1`).
    -   Expand domain-specific or uncommon initialisms on first use in the body
        (e.g., `Data Access Layer (DAL)`), leaving common acronyms (API, CL,
        RPC, SQL, UI) as-is and unbackticked.
    -   Verify service names and initialisms in the codebase rather than
        guessing from directory paths.

## References & Links

-   Place all associated references on a single comma-separated line directly
    below the body, optional rationale, or optional verification line (without a
    section prefix like `Related CLs:` or `Design:`).
-   Keep human-facing engineering docs (go/ shortlinks, Google Docs, published
    RFCs or specs) over PRDs, product briefs, or project trackers when
    available.
    -   Leave internal AI working specs (`ai-spec.md` and legacy
        `experimental/.../design.md`) out of CL descriptions so human reviewers
        see only specs meant for them.
-   Use one consistent link format per target type (see
    `commit-template-and-examples.md` for exact syntax):
    -   Plain go/ shortlinks: write bare and unbackticked (e.g.,
        go/example-design) so Critique linkifies them automatically.
    -   Other docs without a go/ shortlink: `[Doc Title](URL)` (paired with
        `MARKDOWN=true`).
    -   Related CLs: Markdown link with a plain-English relationship and the cl/
        ID in parentheses (paired with `MARKDOWN=true`).
    -   Parent or project tracking bugs (keeping the CL's direct tracking bug in
        `BUG=` or `FIXED=`, paired with `MARKDOWN=true`): Markdown link with
        `"Project tracking bug"` and the b/ ID in parentheses for a single
        generic tracker, or distinct plain-English relationship labels when
        citing multiple bugs.

## Reviewers & Startblock

-   **Preserve existing routing and autosubmit tags when updating**: Keep
    existing `R=`, `R_FUTURE=`, `CC=`, Startblock blocks, `STARTBLOCK_*`, and
    `AUTOSUBMIT_BEHAVIOR` tags intact when revising a commit description unless
    intentionally changing reviewers or autosubmit settings.
-   **Pre-review runs & silent drafts**:
    -   In automated pre-review `describe_commit` runs where no reviewer tags
        exist yet, leave `R=`, `R_FUTURE=`, `Startblock:`, `STARTBLOCK_*`, and
        `AUTOSUBMIT_BEHAVIOR` out rather than inventing reviewers or calling
        workspace scripts absent in stars (such as `check_approvals.sh`).
    -   On silent local draft uploads (`cashpw-upload`), leave `Startblock:`,
        `R=startblock`, `STARTBLOCK_*`, and `AUTOSUBMIT_BEHAVIOR` out unless
        explicitly asked to mail or stage reviewers or Startblock (so explicit
        `R_FUTURE=<reviewer>` staging on unmailed `corpagent-*` drafts remains
        permitted when requested).
-   **Mailing, reviewer assignment & Startblock**: Read
    `~/.config/ai/prompts/references/commit-reviewers-and-startblock.md` (when present) when mailing CLs, assigning or staging reviewers
    (`R=`, `R_FUTURE=`), verifying `Required_Review=0`, or configuring
    Startblock.

## Structure & Footer Tag Ordering

-   Arrange sections top-to-bottom as: top-line, optional body, optional
    rationale, optional verification line (`Verified: ...`), optional
    comma-separated references, optional Startblock `<details>` block, any
    `JJCOPY:` lines, and one contiguous `KEY=VALUE` footer block at the bottom.
-   Keep `JJCOPY:` lines right above all `KEY=VALUE` footer tags (outside and
    below `</details>`) so `jj piper upload` preserves move and copy history.
-   Order applicable footer tags to match `<template>` in
    `commit-template-and-examples.md`:
    -   Tracking (`BUG=`, `FIXED=`) → routing (`R=startblock`, `R=`,
        `R_FUTURE=`, `CC=`) → `TESTED=` → options (`WANT_LGTM=ALL`,
        `MARKDOWN=true`, `RUN_TAP_AT_HEAD=true`) → autosubmit
        (`STARTBLOCK_AUTOSUBMIT=yes`, `AUTOSUBMIT_BEHAVIOR=SYNC_SUBMIT_CLEANUP`)
        → `COSMOS_*` → provenance (`CONV=<conversation_id>`, with `TAG=agy` as
        the very last line).
    -   Include conditional tags only when they apply (`WANT_LGTM=ALL` when
        multiple reviewers must approve, `MARKDOWN=true` when using Markdown
        formatting, links, or `<details>`, `RUN_TAP_AT_HEAD=true` on
        multi-project changes, and `TESTED=` only for observed checks on final
        code).
-   Keep existing `COSMOS_*`, `CONV=`, and server-side or Startblock tags (such
    as `STARTBLOCK_STAGE=`) when updating a description:
    -   Place `COSMOS_*` tags above `CONV=<conversation_id>` and `TAG=agy` so
        `jj.PrepareDescription` does not classify them as misplaced bottom
        footers and trigger extra rewrites or uploads.
    -   In interactive Jetski sessions, place `CONV=<conversation_id>` right
        above `TAG=agy`.
    -   In automated Cosmos runs without an existing `CONV=`, leave `CONV=` out
        rather than inventing one.
-   Keep presubmit-bypass tags (`NO_TESTING=`, `PRESUBMIT=`) out of commit
    descriptions.
-   Choose `FIXED=` vs. `BUG=` accurately:
    -   Use `FIXED=<id>` when the commit completes the bug or leaf task's
        acceptance criteria (and on the final slice of a stack) so submission
        closes the issue in Buganizer.
    -   Use `BUG=<id>` when the commit is an incremental stack slice or
        references a parent or project tracking bug that stays open after
        submission.
    -   Keep `BUG=` and `FIXED=` disjoint for any single bug ID so submission
        intent stays unambiguous.
    -   Include only verified bug IDs from the task or user.

</commits>
