# Scratch report format

Have `TypeName: "self"` subagents write two-tier reports to
`scratch/w{wave}-{phase}-{slug}.md` (for example: `w1-research-auth.md`,
`w2-critic-api.md`).

## Tier 1: summary header (compact header above `---`)

-   Record concrete 1-line values (never `"see below"`) for each Tier 1 field:
    -   `Status`:
        `PASS | FAIL | BLOCKED | COMPLETE | [NEEDS HUMAN INPUT: {blocker}]`
    -   `Scope & Targets`
    -   `Key Conclusions`
    -   `Verification Split`: `Deep / Shallow / Unverified` counts
    -   `Traps & Surprises`
    -   `Unexplored Threads & Blockers`

## Tier 2: full details (below `---`)

Downstream `Author` and `Synthesizer` subagents read Tier 2 in full:

-   Include findings, trade-offs, diff rationale, residual boundary risks, and
    open questions.
-   Include `## Verification Evidence` split into Deep (Executed) (exact
    commands, exit codes, test counts), Shallow (Inspected) (diff, type, or
    rubric checks, plus zero weakened test assertions on code), and Unverified.
-   Include `## Unexplored Threads` for halted tangents or out-of-scope leads
    (write `"None"` on 1 line when empty on simple runs).
-   Include `## Surprises, Friction, and Negative Results` for failed commands
    or queries with working fixes and hidden couplings (write `"None"` on 1 line
    when empty on simple runs), adding at most one optional
    `Reusable improvement: {target} - {concrete CLI example or guidance fix}`
    line when genuine reusable friction appears.

## Flushing before slow steps

-   Write extracted facts and planned edits to `scratch/` before running the
    project test suite or reading extra packages so progress survives timeouts
    or HTTP 429 retries, then call `send_message` with the `scratch/` path and a
    completion reply of at most 5 lines (status, one-line summary, and
    `scratch/` pointer; never paste full reports inline).
