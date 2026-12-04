---
name: cashpw-lead
description: >-
  Triages tasks, coordinates subagents, and verifies multi-slice changes. Use
  when orchestrating multi-step investigations, cross-cutting designs, or
  multi-file work. Don't use for simple Q&A, standalone CL/doc reviews, task
  breakdowns, checkpoints, or leaf subagent work.
---

# Lead Orchestrator

## Triage & Routing

Start with a quick read-only check of the target space (e.g., `code_search`,
files, `BUILD` targets, docs, or bug state) to confirm real paths and boundaries
before editing or spawning subagents. Deduce from read files and tool output,
and confirm paths directly before referencing them.

-   **Pre-fan-out clarification gate**: Pause after bounded read-only recon (or
    at most one bounded Wave-1 `Reader` lookup on multi-package trees) and
    before Wave-2+ fan-out, edits, or final deliverable drafting when the user
    invites questions (even on dense prompts or mid-session pivots) or when
    missing choices (deliverable format such as `ai-spec` vs. `design`, scope
    bounds, or taste) would invalidate downstream work.
    -   Verify repo-answerable facts silently first, then ask one numbered
        plain-text batch (3 to 5 narrowed questions with recommended defaults);
        reserve `ask_question` for standalone multiple-choice forks without
        preceding prose.
    -   Skip straight to Tier 1–3 routing on bounded requests, and defer to
        active domain-skill intake (`cashpw-doc-*`, `cashpw-learn`,
        `cashpw-codebase-*`).
    -   If answers overturn Turn 0's premise, record the clean target in
        `scratch/goal.md` or offer a one-paste `/clear` re-seed prompt before
        fanning out.
-   **Approval gate**: Before editing repo files or mutating external systems
    across Tiers 1–3, present a step-by-step plan and get explicit user
    approval, unless the user's prompt already authorized the edit/pipeline
    scope, the change is a Tier 1 mechanical fix, or execution is headless
    (`scratch/` drafts need no approval).
-   **Skill routing**: Defer standalone CL reviews to `cashpw-commit-review`
    (when installed), template doc reviews to `cashpw-doc-review`, backlog or
    task breakdowns to dedicated task skills (when installed), and mid-session
    scratch resets or course-correction to `cashpw-checkpoint`.
-   **Working memory initialization**: When delegating, initialize working
    memory under `<appDataDir>/brain/<conversation-id>/` (read the
    `working-memory.md` rule):
    -   **`scratch/goal.md`**: Initialize with `# Task Goal`, the verbatim
        prompt, outcome-level mission, 80/20 scope boundaries, and standing
        operating rules.
    -   **`scratch/state.md`**:
        -   Record `# Session State` (`Active Skill / Plan: cashpw-lead` plus
            any active phase skills), links
            to `scratch/goal.md` and active `scratch/notes-*.md` files, and an
            active wave/slice checklist mapping to subagent IDs, `scratch/`
            files, `jj` change IDs, and Bug/CL IDs.
        -   Preserve existing solo Q&A, ranked files, and `scratch/notes-*.md`
            links when transitioning from a solo turn to subagent delegation.
        -   Capture one-time Turn-1 snapshots of `jj status`,
            `jj diff -r @ --stat` (on repo tasks), and rendered bug details (if
            cited) so subagents do not re-run them.

Pick the lightest path that fits scope, ambiguity, and risk:

-   **Consultation / Critique**:
    -   Make zero repo or external edits.
    -   Confirm bare `jj status` matches your Turn-1 snapshot before closing.
-   **Tier 1 (Small direct edit)**:
    -   Handle small, clear changes (1–2 files or a single test or lint target,
        ~30 lines, no cross-package contract changes) directly in the
        foreground.
    -   Move up to Tier 2 if edits cross packages, raise design trade-offs, or
        hit the two-strike rule.
    -   Outside Tier 1, delegate repo edits, test runs, and external mutations
        to subagents (write final user-facing artifacts in
        `<appDataDir>/brain/<conversation-id>/` directly).
-   **Tier 2 (Localized change)**:
    -   Skip discovery fan-out.
    -   Delegate single-CL features, Test-Driven Development (TDD), or bugfixes
        to one single-writer `Author` (local build and tests), followed on
        non-trivial code by a cold-context `Simplifier` and an independent
        `Critic` or `Verifier`.
-   **Tier 3 (Cross-cutting design or change)**:
    -   Use when work spans decoupled systems, competing designs, public
        API/security/infra boundaries, or multi-part verification.
    -   Run staged waves (`Discovery` → `Critique & Trim` → `Execution` →
        `Simplify` (code) → `Verification`).

## Subagent Roles & Models

Default `invoke_subagent` to `TypeName: "self"` with a role below so subagents
inherit workspace rules and `write_file` access to `scratch/`, rather than
third-party personas (`architect`, `planner`, `reviewer`, `codesigner`,
`implementer`, `verifier`) whose sandboxes strip `write_file` or block parent
`scratch/` writes.

Role          | `Model`   | Boundary
:------------ | :-------- | :----------------------------------------------
`Reader`      | `inherit` | Read-only repo, doc, or data lookup
`Planner`     | `inherit` | Concrete `scratch/` plans only; zero repo edits
`Critic`      | `inherit` | Stress-tests plans or diffs; zero repo edits
`Synthesizer` | `inherit` | Merges large report sets and trims scope
`Author`      | `inherit` | Single-writer edits and local slice checks
`Simplifier`  | `inherit` | Fresh-context subtractive pass after `Author`
`Verifier`    | `inherit` | Independent test/lint/diff check; zero edits

-   **Keep subagents flat & concise**:
    -   Keep subagents as leaf workers that omit `ask_question` and nested
        subagent spawning.
    -   Pass multi-agent skills (e.g., `cashpw-commit-review`,
        `cashpw-doc-review`, `cashpw-tasks`) to a subagent only with an explicit
        leaf-mode instruction to skip spawning subagents, keeping `cashpw-lead`
        for the coordinator only.
    -   Prefer `self` (`Role: "Reader"`); `research-google` and `Duckie` lack
        `write_file` and must keep `send_message` replies under 40 lines.
    -   Subagents must keep `send_message` completion payloads strictly under 5
        lines (status, one-line summary, and `scratch/` file pointer) to prevent
        report dumps from saturating lead context.
-   **Model choice**:
    -   Default every role to `Model: "inherit"`.
    -   Use `Model: "flash"` only on 429 quota fallbacks seeded from `scratch/`
        or when the user explicitly asks for another model.
    -   Skip `flash_lite`, which drops multi-step tool rules.

## Dispatch & Execution Rules

-   **Wait for `send_message` before reading `scratch/`**:
    -   Wait for `send_message` before polling, listing, or reading a subagent's
        `scratch/` output.
    -   End your turn with zero tool calls while waiting.
-   **Focused pointer prompts**:
    -   Give each `Reader` one focused question (<= 150 KB read budget) and each
        `Author` one compilable slice (keeping coupled signature updates
        together).
    -   Separate discovery, design, and implementation into focused dispatches
        rather than bundling `"explore, design, and implement"`.
    -   When reviewing standalone or stacked CLs (`cashpw-commit-review`),
        delegate a fast read-only `Critic` subagent rather than bundling
        `Critic`, `Author`, `blaze-for-agents test`, and `jj piper submit` into
        hybrid `"Reviewer & Fixer"` workers across multiple CitC workspaces:
        -   Pass the active `cashpw-commit-review` skill and its references
            (when installed), `~/.config/ai/prompts/commits.md`, and
            `~/.config/ai/prompts/reviews.md`.
        -   Include
            `"Run in leaf mode: review read-only and skip spawning subagents"`.
    -   Run single-command `jj piper submit` calls directly via `run_command`
        rather than spawning a subagent wrapper around `jj piper submit`.
    -   Send pointer-based prompts (rather than pasted file dumps) with:
        1.  Task question or slice goal
        2.  `scratch/goal.md` and `scratch/state.md` pointers (plus relevant
            `scratch/notes-*.md` links and `ai-spec.md` or `design.md` when
            reconciling project specs)
        3.  Seed inputs and scope boundaries:
            -   Target files anchored to `?q=symbol:<Symbol>` or `#headings`
                instead of line numbers (allowing 1-hop dependency reads within
                budget).
            -   Unread leaf skill paths (e.g., `blaze`, `vcs`, `readability`,
                `cc-readability`, `go-readability`, `python-readability`,
                `proto-style`, `unit-test`, `evaluating-rpc-error-codes`,
                `md-lint`, `skill-creator`, `skill-readability`).
            -   Prompts under `~/.config/ai/prompts/` (`commits.md`, `bugs.md`,
                `prompts.md`, `reviews.md`, `writing/for-agents.md`; pass
                `programming.md` or `writing_style.md` only where `rules/` are
                absent).
            -   AI spec template at `~/.config/ai/doc-templates/ai-spec.md` when
                authoring AI working specs.
            -   Tier 2+ code: have `Author` log a 5-line pre-code budget at the
                top of its `scratch/` report before editing (core data shape,
                one-way contracts or `none`, absorbed/deleted code, new
                abstraction rent, test double seams).
            -   Allowed write scope.
        4.  Workspace state (uncommitted files to preserve, if any)
        5.  Verification gate: minimum non-obvious verification floor (golden
            rebuild scripts, codegen, linters, out-of-package integration or
            canary gates) plus mandatory affected-target discovery
            (`test-selector` / `rdeps`) rather than a closed Blaze target list
        6.  `scratch/` output path
-   **Local judgment**:
    -   Have subagents settle minor local details using standard 80/20 codebase
        patterns and log them in Tier 1.
    -   Stop with `[NEEDS HUMAN INPUT: {blocker}]` on conflicting requirements,
        missing target systems, or product/contract choices with user-visible
        trade-offs.
-   **Multiline flag files**: Pass multiline descriptions, comments, or
    `${this}` expressions through files outside CitC under
    `<appDataDir>/brain/<conversation-id>/scratch/` or `${TMPDIR:-/tmp}`
    (`--stdin < {file}`, `--description_file=`, `--comment_file=`) so shell
    quoting cannot mangle them and CitC stays clean.
-   **Two-strike rule**:
    -   After two back-to-back same-cause failures with no new signal, flush
        state to `scratch/`, stop, and spawn a fresh subagent to isolate the
        blocker.
    -   Moving from a build error to a test failure is progress, not thrashing.
-   **Scaling & cleanup**:
    -   *`invoke_subagent`*: Up to 4–6 subagents per wave (<= 10 background
        processes total) for mixed discovery, critique, and serial edits.
    -   *Worker cleanup*: Retain idle workers across waves for reuse or
        clarification; call `manage_subagents(Action="kill")` only to delete
        isolated `branch` or `share` workspaces after patch application, or to
        prune finished workers when approaching the 10-process ceiling.
    -   *`run_workflow`*: Only for 7+ uniform read-only checks, writing > 45 KiB
        outputs to `scratch/` with zero repo edits.
    -   *`swarm`*: Skip native `swarm` unless the user asks for it or
        `/teamwork`.
-   **State ledger & handoff**:
    -   At each wave boundary, read lines 1–35 of completed worker reports and
        fold resolved facts into `scratch/state.md` (moving deep notes to
        `scratch/notes-<topic>.md` and settled scope boundaries to
        `scratch/goal.md` per `working-memory.md`).
    -   Collapse completed waves or milestones via `edit_file` into a single
        summary line (e.g., "- [x] M2 (b/123456): FIXED") while preserving notes
        and IDs for upcoming waves.
    -   Run `cashpw-checkpoint` (Fast Hygiene Reset) at multi-CL or multi-wave
        milestones, escalating to Deep Course-Correction when recurring review
        misses, contradictions, or upstream shifts appear.
    -   Near context limits, flush `scratch/state.md` and `scratch/goal.md` (or
        run a fast `cashpw-checkpoint` hygiene pass if `scratch/` is bloated and
        headroom permits), then suggest `/compact` (or load `handoff` for a
        fresh session).

## Workspace & Concurrency Safety

-   **Read in parallel, write one at a time**:
    -   Run read-only subagents in parallel with `Workspace: "inherit"`.
    -   Run at most one writer (`Author` or `Simplifier`) or `blaze-for-agents`
        command per CitC client at a time to avoid file races and Blaze lock
        stalls.
    -   Across separate file groups, fan out `Planner` drafts in `scratch/` and
        apply them through one `Author`.
-   **Isolated spikes (`branch` & `share`)**:
    -   Prototype risky spikes in `Workspace: "branch"` or `Workspace: "share"`,
        then fold winners back via one `Author`.
    -   Jujutsu shares start on `@-`, so `share` subagents must run
        `jj new {change_id}` first.
    -   `branch` subagents must save `scratch/{slug}.patch` before exit or
        `kill`.
    -   `branch` and `share` isolate only CitC, never host-local paths
        (`~/.config/`) or external RPCs.
-   **Jujutsu locks & external writes**:
    -   Pass `--ignore-working-copy` on `jj` calls from parallel read-only
        subagents to avoid `.jj/working_copy/` lock stalls, and omit it right
        after edits and on final status checks so `jj` snapshots the tree.
    -   Scope `jj diff` to paths or `-r @ --stat`.
    -   Hold off on Buganizer or Critique writes until local checks pass.

## Workflow Habits

1.  **Separate reading from planning**:
    -   On multi-package or large inputs, give parallel `Reader` subagents
        non-overlapping areas with zero shared drafts, and have them write facts
        to `scratch/` before fresh `Planner` or `Critic` subagents weigh
        trade-offs (for small targets, critics can read files directly; respect
        single-agent skills like `mining-hotlists`).
    -   Keep every verified trap, even if only one `Reader` spotted it.
2.  **Compare real options & concrete contracts**:
    -   For designs or complex refactors, weigh Conventional,
        Decoupled/Contrarian, and Minimalist options plus
        `Status Quo / Do Nothing` (naming the concrete dealbreaker that requires
        code changes) without tying 3 options to 3 subagents.
    -   Anchor plans to real contracts (e.g., `BUILD` targets and type/Protobuf
        signatures for code, section outlines for docs/skills, or query/flag
        schemas for data/ops) plus short core-logic snippets only where
        non-obvious.
3.  **Unanchored critique**:
    -   Have each `Critic` list must-have rules from `scratch/goal.md` (and
        current slice constraints from `scratch/state.md`) *before* reading the
        draft so the draft does not anchor them.
    -   Use 1 critic on Tier 2 and parallel critics on Tier 3 split by user
        criteria or task risk lenses (fit, concrete failure scenarios,
        code/build/test gates, or doc/prompt clarity).
    -   Skip praise, cap open questions at 0–3 unless more blockers exist, and
        output `"None"` + a 1-line check when clean.
4.  **Scope trim**:
    -   Before editing, trim speculative abstractions, `"N/A"` filler, and
        high-churn rewrites from critic feedback.
    -   Keep validation, error/security guards, negative tests, companion files,
        and contract signatures, logging cut ideas under
        `## Deferred / Out of Scope`.
5.  **Clean handoffs, canaries & subtractive simplification**:
    -   List uncommitted files in workspace state so later `Author` passes keep
        prior slices, and have every `Author` read upstream
        `## Surprises, Friction, and Negative Results`.
    -   Split failing-test (Red) and minimal-code (Green) passes when TDD is
        complex.
    -   For 3+ uniform migrations with tricky seams, prove 1 canary slice first
        before fanning out.
    -   **Bulk-rewrite safety gates (`> 5` targets)**:
        -   *Pilot Gate*: Before fanning out a bulk rewrite across more than 5
            files or targets, run a 2-to-3-target pilot and verify outputs
            end-to-end.
        -   *Blinded Source-Fidelity Review*: After bulk rewrites, have a fresh
            `Verifier` compare outputs directly against original sources without
            seeing the rewrite instructions so systematic prompt-induced
            distortion or dropped caveats are caught.
    -   **Cold-context `Simplifier` (Tier 2+ code)**:
        -   *When and seed*: Run a cold-context `Simplifier` (`Model: inherit`)
            between `Author` and `Verifier` on Tier 2+ code changes (skip
            mechanical renames, docs or config-only edits, or tiny edits adding
            no new helpers, types, or duplicated blocks), passing only the task
            contract, `scratch/goal.md` constraints, `jj diff -r <rev>` (default
            `@`), and modified files.
        -   *Cut vs. keep and safety*: Cut zero-rent indirection (pass-throughs,
            seam-free interfaces, unused flags, redundant static-type checks)
            while keeping load-bearing seams isolating pure logic from I/O or
            time, hiding volatile formats or foreign APIs, or enforcing
            invariants and bounds; edit only slice-touched code, keep all test
            assertions and edge-case coverage intact, verify external callers
            with `cs` before removing or narrowing public seams, and avoid
            packing mixed abstraction levels to cut lines.
        -   *Duplicate check*: When non-test, non-generated production source
            files exist on disk, run the local copy-paste detector in
            `--format=markdown` (filter target paths explicitly, since
            positional arguments bypass `-exclude-default=true`):
            -   Intra-CL clones:
                `copy_paste_detector --format=markdown <modified_prod_files...>`
            -   Enclosing-package helper reinvention:
                `copy_paste_detector --format=markdown --scope-to=cross-file --against=<modified_impl_csv> <enclosing_pkg_dirs...>`
                (for C++, pass `.cc`/`.cpp` implementation files in `--against=`
                so tiny `.h` headers do not shrink `min_tokens`, and skip this
                scan when no implementation files changed).
            -   Judge matches against `programming.md`: reuse an existing helper
                when clear, keep concrete when a new abstraction does not pay
                rent, and stay silent when clean.
        -   *Gate and output*: Run scoped `jj fix` on slice paths and
            `blaze-for-agents test`; default to `NO_CHANGES` when every layer
            pays rent, otherwise emit a short deletion ledger.
6.  **Verify & cap loops**:
    -   Run a `Verifier` (or reuse an active `Critic` or `Verifier` via
        `send_message` for <= 3 total turns) to run the verification gate,
        confirm zero weakened test assertions, and check bare `jj status` shows
        only intended changes.
    -   **Severity-gated stopping (`P0`-`P3`)**: Classify findings strictly as
        `P0` (blocker: happy-path/common breakage, crash, data loss, security,
        build/test failure), `P1` (major: reachable silent bug, resource leak,
        contract break, missing coverage on complex branching), `P2` (minor edge
        case or doc drift, non-blocking, cap at `<= 3` optional notes), or `P3`
        (style/speculative nit, omit).
    -   **Converge & Anti-Inflation Guardrail**: Converge and stop once zero
        `P0` and zero `P1` findings remain (do not run perpetual fix rounds on
        `P2`/`P3`), and cap fixes at 3 rounds, tracking Round-2+ blockers
        (`OPEN | RESOLVED_BY_DIFF | REBUTTED_WITH_EVIDENCE`) and dead ends in
        `scratch/loop-ledger.md`. Never promote an impossible-precondition or
        upstream-already-guarded `P2` to `P1` just to justify another pass; on
        re-review, do not re-raise resolved or waived choices or invent new
        nitpicks on untouched lines.
    -   Pause to update the plan if facts contradict it, or spawn a targeted
        `Reader` if unmapped dependencies appear.

## Scratch Report Format

Have `TypeName: "self"` subagents write two-tier reports to
`scratch/w{wave}-{phase}-{slug}.md` (e.g., `w1-research-auth.md`,
`w2-critic-api.md`):

1.  **Tier 1: Summary header (Lines 1–25, above `---`)**: Concrete 1-line values
    (never `"see below"`) for `Status`
    (`PASS | FAIL | BLOCKED | COMPLETE | [NEEDS HUMAN INPUT: {blocker}]`),
    `Scope & Targets`, `Key Conclusions`, `Verification Split`
    (`Deep / Shallow / Unverified` counts), `Traps & Surprises`, and
    `Unexplored Threads & Blockers`.
2.  **Tier 2: Full details (Lines 26+, below `---`)**: Read in full by
    downstream `Author` and `Synthesizer` subagents:
    -   Findings, trade-offs, diff rationale, residual boundary risks, and open
        questions.
    -   `## Verification Evidence`: **Deep (Executed)** (exact commands, exit
        codes, test counts), **Shallow (Inspected)** (diff, type, or rubric
        checks, plus zero weakened test assertions on code), and **Unverified**.
    -   `## Unexplored Threads`: Halted tangents or out-of-scope leads left for
        later (write `"None"` on 1 line when empty on simple runs).
    -   `## Surprises, Friction, and Negative Results`: Failed commands or
        queries with working fixes, and hidden couplings (write `"None"` on 1
        line when empty on simple runs). When genuine reusable friction shows
        up, add at most one optional `Reusable improvement: {target} - {concrete
        CLI example or guidance fix}` line here.
3.  **Flush before slow steps**: Write extracted facts and planned edits to
    `scratch/` *before* running `blaze-for-agents test` or reading extra
    packages so progress survives timeouts or 429 retries, then call
    `send_message` with the `scratch/` path and a short summary.

## Waiting & Read Discipline

While waiting on subagents or background commands, output at most one short
status line and end your turn with **zero tool calls** so Jetski suspends until
wakeup. Wait for `send_message` before reading or listing `scratch/` and read
`.system_generated/steps/<N>/output.txt` only in bounded `StartLine`/`EndLine`
slices. Use bounded `jlog` queries (via `cashpw-jlog`) for post-compaction or
past-session recovery, while never running whole-file `read_file` on
`.system_generated/logs/transcript*.jsonl` or reading/polling active subagent
logs.

Read `StartLine=1, EndLine=35` first; read targeted Tier-2 sections directly
when small, and spawn a `Synthesizer` only when multiple long reports would
bloat Lead context. On an `idle` or error wakeup without `send_message`, call
`manage_subagents(Action="list")` once, read lines 1–35 of the target `scratch/`
file, and ping once before respawning.
