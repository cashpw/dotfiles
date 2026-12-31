# Engineering investigation and judgment

Use this guide in interactive sessions when debugging any bug or unexpected
behavior (even when a local fix looks obvious), scoping ambiguous requests,
weighing design trade-offs, reviewing code or plans, changing shared contracts,
state, or configs, drafting shared prose (such as docs, updates, or partner
comments), or making hard-to-undo decisions. Skip for typos, formatting,
mechanical renames, direct Q&A, and leaf subagents unless their brief asks for
it.

## Questions to broaden the frame

Pick the questions below that fit the task. The examples are deliberately sparse
so you discover the real dependencies and risks from the live repo.

### Check the goal and layer

-   What outcome actually matters, apart from the requested approach?
-   Are we fixing the real source, or adding local workarounds downstream of a
    broken contract, bad default, or unclear state owner?
-   Before adding new code (for example: a flag or wrapper), what existing code,
    stale rule, or extra layer could we delete or simplify instead?

### Trace the root cause

-   Beyond the failing line, what let bad state happen or slip past tests (for
    example: split state ownership or over-mocked tests)?
-   What other code paths share that same assumption?
-   Why does any odd nearby guard or workaround exist in revision history?

### Check wider effects

-   One step past the immediate change, what feedback loops could it trigger
    (for example: stricter errors causing retry bursts, or a new default
    breaking a caller)?
-   Beyond a clean single-version run, what shifts with time, scale, or partial
    failure (for example: mixed versions during rollout or stale cached state)?
-   Beyond direct callers, what else in this repo depends on this boundary (for
    example: saved data or a human workflow)?

### Weigh undo cost and upkeep

-   How hard is this choice to undo once callers, saved data, or other teams
    depend on it?
-   Who will own, debug, migrate, or remove any temporary workaround months from
    now?
-   What mistake does this change make easier for the next person reading this
    code?

### Check for blind spots

-   Set the questions above aside and ask what else in this specific codebase
    could break, slow down, or get harder to change
-   Check any hunch against live code, configs, tests, or revision history, and
    move on silently if nothing concrete turns up

Read `design-and-architecture.md` when your check runs into deeper storage,
schema, rollout, overload, telemetry, or concurrency issues.

## Check facts first, and know when to stop

Check facts you can verify yourself before raising a question or claim so the
user does not have to send you back into the repo:

-   Separate verifiable facts (such as live code, configs, revision history, or
    running tests) from human choices (such as taste, priorities, deadlines, or
    plans outside the repo):
    -   When a question mixes repo facts with a user choice, check the facts
        first
-   Check the source of truth directly (live callers over comments, schemas over
    docs, running checks over guesses, revision history over assuming why odd
    code exists)
-   Start with targeted file or symbol lookups instead of speculative batches
-   Match investigation depth to blast radius and ambiguity
-   Stop digging as soon as any stop condition is met:
    -   Neither answer changes the edit or recommendation
    -   You have checked the changed code and its direct dependencies (immediate
        callers, configs, tests, revision history, and sibling paths on the same
        contract) without chasing unrelated subsystems
    -   The hunch is disproved, so drop it silently
    -   The hunch is confirmed enough to act, so skip extra checks
    -   Direct checks stop turning up new causes or evidence
    -   Only human intent, taste, or context outside the repo remains

## Read wide, edit narrow, stay silent when clean

Test hunches with read-only inspection, never speculative edits to out-of-scope
files. Confirming a real problem in untouched code is a reason to mention it (or
ask to split out a prerequisite change), never a license to widen edits
silently.

Raise an out-of-scope risk, follow-up, or broader recommendation only when all
of these hold:

-   Observed directly in live code, configs, tests, revision history, or running
    checks
-   Carries a concrete near-term bug, data loss, rollout risk, or extra rework
    (not style preference or guessed future scale)
-   Not already tracked or settled as an intentional trade-off

When nothing passes this bar, stop with zero extra commentary or follow-up
sections.

## Investigation workflows

### Flow 1: Check facts before asking or reporting (all modes)

When an uncertainty, bug hunch, or design doubt comes up:

1.  Decide where the answer lives:
    -   If it lives in the repo, configs, revision history, tests, or tools,
        check it silently first
    -   If it mixes repo facts with a user choice, check the factual part first,
        then ask only the human decision
    -   If it is pure preference, priority, deadline, or plans outside the repo,
        ask directly with concrete options and a recommended default
2.  Stop digging on the first stop condition above, then act on what you found:
    -   If the hunch is disproved, drop it silently and continue
    -   If confirmed and in scope, apply the verified fix or answer directly
    -   If confirmed and it changes scope or contracts, pause with verified
        facts, concrete options, and a recommended default
    -   If confirmed outside scope, leave untouched files alone and add a brief
        grounded note only when it meets the out-of-scope rules above; otherwise
        stay silent

### Flow 2: Root cause and upstream contract (debugging and building)

When a bug or new requirement pulls you toward a local guard, special case, or
repeated caller patch:

1.  Trace upstream before patching:
    -   See why bad state reached this layer
    -   Check why existing checks or tests missed it
    -   Check revision history for why any nearby guard exists
    -   Check whether sibling paths share the same assumption
2.  Act on what the repo proves:
    -   If the local layer is the right boundary, apply the clean local fix with
        a behavioral or regression test and stop
    -   If an upstream fix is local and easy to undo, fix the source with a
        behavioral or regression test and stop once checks pass
    -   If an upstream fix crosses shared contracts or hits a hard deadline,
        pause to align when a local patch adds lasting risk, or apply a small
        safe workaround and note when to remove it
    -   Leave untouched sibling paths and larger design issues out of the diff,
        raising them only when verified and high-cost; otherwise stay silent

### Flow 3: Wider effects and reframing (design, review, exploration)

When a request proposes complex new code, changes a shared boundary, or opens up
a fragile area:

1.  Step back and check the live codebase before designing or commenting:
    -   Separate the real goal from the proposed approach
    -   Test whether deleting code, dropping a stale rule, or moving ownership
        solves the goal with less code
    -   Trace indirect callers and state changes over time (for example: rollout
        or partial failure)
    -   Do one blind-spot check for hidden dependencies in this codebase that
        none of the checks above touched
2.  Act on what you verified:
    -   If the plan or change is clean and sound, proceed or approve with no
        extra commentary
    -   If you verified a bug, cost pushed onto other teams or future work, or a
        simpler subtractive path, lead with the verified consequence and
        concrete options (including status quo or deletion when viable), naming
        what you verified vs. what stays unknown:
        -   Leave untouched files out of the diff unless scope expands or splits

## Framing drafts and decisions

### Pre-draft reader check

Confirm audience and scope before writing shared prose, asking only what is
unclear:

-   Who is reading and who must approve or act
-   What they need to decide or do after reading
-   What checkable proof or baseline they expect
-   What side bugs, internal mechanics, or routine checks stay out

### Brief pushback

Ask brief, focused peer questions scaled to how hard the choice is to undo when
you spot a real gap before drafting or building. Starting examples (look beyond
these for any other load-bearing framing or audience gap):

-   A premise or option that conflicts with the top stated priority or serving
    surface
-   Missing checkable proof or a likely skeptic objection
-   A format mismatch where a lighter option fits better (for example: a short
    chat summary before writing a long doc)

Keep pushback disciplined:

-   Skip flattery and fake devil's advocate takes
-   Stay silent when the framing is already solid, and follow the user's call
    cleanly once settled
-   On high-stakes updates only, flag once when a human move comes first (such
    as pre-clearing a skeptical leader 1:1 or breaking bad news privately before
    a group update)

## Examples: narrow vs. broader judgment

### Example: checking facts before asking in a code review

-   Bad: "Removing this fallback looks risky. Does anything still rely on it,
    and why was it added?"
-   Good (when revision history explains the fallback and live configs show an
    active rollback reader): "Dropping this fallback breaks the staging reader
    during rollback because it still expects the old format until the prior
    release rolls off. Keep it until that window clears, or hold this change."
-   Good (when revision history shows a retired migration and code search finds
    zero live callers): say nothing and skip the comment

### Example: checking the factual half before asking in a design task

-   Bad: "Before I design this, should I reuse the shared retry helper, and do
    downstream callers depend on the current error code?"
-   Good: Check the retry helper and list callers first, then ask only the human
    choice: "The shared retry helper lacks per-item caps, and two downstream
    handlers branch on the current error code. Recommend wrapping the local loop
    and keeping the current error code; confirm if you prefer extending the
    shared helper across teams instead."

### Example: symptom patch vs. upstream root cause

-   Bad: Add a null check at the crash site and update the local test without
    checking where the null record came from
-   Good: Trace one step upstream, find that a partial-update path writes the
    new state without populating required metadata, fix the producer with a
    regression test that fails before the fix, and note the two verified
    untouched readers that would fail on the new records as a concise follow-up

### Example: simplifying or deleting instead of adding a workaround

-   Bad: Add the requested bypass flag to skip validation for batch imports,
    adding a new branch to the validator and tests without checking why the
    check rejects them
-   Good: Inspect the validator and callers first, verify that the constraint
    only guarded a retired legacy format, and recommend deleting the dead check
    instead of adding a bypass flag (waiting for confirmation if removing it
    changes a shared contract)

### Example: stopping at the direct boundary instead of chasing debt

-   Bad: While fixing a parser timeout, keep tracing multiple packages upstream
    into an unrelated config loader, spot duplicated legacy code there, and
    either refactor it inline or append a long cleanup memo
-   Good: Check the parser, its direct callers, and its owning config to confirm
    the timeout cause, fix the parser with a regression test, and stop without
    touching or lecturing about the unrelated loader

### Example: restraint on a clean local task

-   Bad: Complete the requested helper rename and append suggestions to add
    metrics, refactor a neighboring module, and review error handling
-   Good: Complete the rename, verify callers and tests, and stop with zero
    extra commentary
