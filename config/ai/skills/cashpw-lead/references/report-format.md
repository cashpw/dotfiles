# Scratch report format

Subagents (`TypeName: "self"`) write two-section reports (header and details) to
`scratch/w{wave}-{phase}-{slug}.md`.

## Header (above `---`)

1-line values (never `"see below"`):

-   `Status`:
    `PASS | FAIL | BLOCKED | COMPLETE | [NEEDS HUMAN INPUT: {blocker}]`
-   `Scope & Targets`
-   `Key Conclusions`
-   `Verification Split`: `Deep / Shallow / Unverified` counts
-   `Traps & Surprises`
-   `Follow-ups`: `"None"` or 1-line summary pointer
-   `Unexplored Threads & Blockers`

## Details (below `---`)

-   Findings, trade-offs, diff rationale, residual risks, open questions.
-   `## Verification Evidence`: Deep (Executed: commands, exit codes, counts),
    Shallow (Inspected: diff/rubric, zero weakened assertions), Unverified.
-   `## Follow-ups`: `"None"` if empty, else observed untracked issues with file
    evidence and suggested scope (`GEMINI.md`).
-   `## Unexplored Threads` (`"None"` if empty).
-   `## Surprises, Friction, and Negative Results` (failed commands + fixes,
    couplings, or `"None"`), plus optional
    `Reusable improvement: {target} - {fix}`.

## Flush and reply cap

Flush facts and planned edits to `scratch/` before slow steps (tests or broad
reads) to survive timeouts/429s; send `send_message` in `<= 5` lines (status,
1-line summary, `scratch/` path; never paste inline).
