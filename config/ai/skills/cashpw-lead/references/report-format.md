# Scratch report format

Subagents (`TypeName: "self"`) write two-tier reports to
`scratch/w{wave}-{phase}-{slug}.md`.

## Tier 1: header (above `---`)

1-line values (never `"see below"`):

-   `Status`:
    `PASS | FAIL | BLOCKED | COMPLETE | [NEEDS HUMAN INPUT: {blocker}]`
-   `Scope & Targets`
-   `Key Conclusions`
-   `Verification Split`: `Deep / Shallow / Unverified` counts
-   `Traps & Surprises`
-   `Unexplored Threads & Blockers`

## Tier 2: details (below `---`)

-   Findings, trade-offs, diff rationale, residual risks, open questions.
-   `## Verification Evidence`: Deep (Executed: commands, exit codes, counts),
    Shallow (Inspected: diff/rubric, zero weakened assertions), Unverified.
-   `## Unexplored Threads` (`"None"` if empty).
-   `## Surprises, Friction, and Negative Results` (failed commands + fixes,
    couplings, or `"None"`), plus optional
    `Reusable improvement: {target} - {fix}`.

## Flush and reply cap

Flush facts and planned edits to `scratch/` before slow steps (tests or broad
reads) to survive timeouts/429s; send `send_message` in `<= 5` lines (status,
1-line summary, `scratch/` path; never paste inline).
