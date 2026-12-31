# Non-technical and leadership writing

Use this guide when writing for product managers (PMs), engineering managers
(EMs), technical program managers (TPMs), and directors across rich-text docs,
1-2 pagers, project or milestone tracking issues, status updates, emails
(launches, slips, escalations), slide decks, and leadership chat pings.

## Reader focus and outcomes

-   Answer the leadership question up front: what user or business problem this
    solves, the schedule or reliability risk, the real trade-offs, and what
    decision or unblock is needed (and by when).
-   Frame changes around user impact, cost, reliability, and dates:
    -   Leave schemas, flags, and internal component names out unless a hard
        external constraint forces a scope or timeline trade-off.
-   Keep internal code identifiers out of prose:
    -   Replace code classes, structs, fields, schemas, and filenames with plain
        domain roles (*"the offline routing fallback"*, *"the billing
        checker"*).
    -   Mark as inline code only a user-visible flag or exact error string when
        a human must recognize or type that literal token (`DEADLINE_EXCEEDED`).
    -   Leave environments, status numbers, and products unformatted.
-   Quantify delivery and rollout clearly:
    -   Give schedule estimates as P50-P90 bounds.
    -   Distinguish "code complete" (checked in) from "rolled out" (serving live
        traffic).

## Scannable mobile layout

Design executive docs and updates so a manager reading on a phone between
meetings gets the ask, status, metrics, and trade-offs in under 60 seconds.

### Top metadata and decision callout

-   List Author, Status (Draft, In Review, or Approved), Last Updated, and
    Approvers in a few short lines at the top.
-   Place the exact decision, owner, deadline, and impact if missed right below
    the title in 1 or 2 plain sentences:
    -   Use a simple top callout box when styling in rich-text docs.

### Tables for metrics and options

-   Replace narrative history with a compact KPI or status table using 1-2 line
    cells:
    -   Cover Metric or milestone, Target, Current, and Delta vs. target (or
        categorical Status values `ON TRACK`, `AT RISK`, `BLOCKED`).
    -   State units once in column headers, right-align numbers, and leave
        metric values unformatted.
    -   Use pinned header rows and subtle status highlighting when rendering in
        rich-text docs.
-   Compare choices in a 2D options table across Option, Schedule impact, Risk,
    and Recommendation:
    -   Mark the preferred row as Recommended.

### Lists, formatting, and deep dives

-   Keep lists and status updates flat, and leave decorative emojis out of
    headings.
-   Leave raw HTML tags (including `<details>`) and footnotes (`[fn:id]` or
    `[^id]`) out of rich-text doc drafts.
-   Keep decisive numbers inline, and move supporting links, deep dives, or
    agent details to a bottom section or a separate rich-text doc or tab (one
    topic per block).

## Emails (launches, slips, and escalations)

-   Send a direct update as soon as a date or scope shifts:
    -   State what changed, the cause, and the user or schedule impact.
    -   Lay out the realistic options (for example: adjusting scope, timeline,
        or staffing) and name the one you recommend.
-   Lead launch notes with user-visible changes instead of internal server terms
    or rollout mechanics.
-   Add if/else decision branches in async threads when they save a round of
    follow-up emails.

## Slide decks

-   Order decision decks around the problem, impact, options, and
    recommendation, putting the ask on slide 1.
-   Write takeaway titles ("Caching cuts P99 latency by 40ms") over topic labels
    ("Latency analysis").
-   Keep live presenter slides sparse, moving rejected options, deep data, and
    background to speaker notes, a read-ahead doc, or an appendix.

## Example: decision and escalation memo

> Decision needed by Oct 20: Approve Option A (add a 2-week shadow stage in
> us-east before global rollout), shifting GA from Nov 1 to Nov 15.
>
> Last week's staging canary caught a 12ms p99 latency regression on payloads
> over 1MB (#1234). We fixed the buffer copy in PR #987, but staging traffic
> does not exercise multi-cluster failover. Running 2 weeks of dark traffic in
> us-east verifies failover at production QPS before customer traffic hits it.

<!-- mdformat off(reason: keep standard GFM table rendering without wrapping) -->

| Option | Schedule impact | Risk | Recommendation |
| :--- | :--- | :--- | :--- |
| A: 2-week shadow in us-east | +2 weeks (GA Nov 15) | Low: catches failover bugs with zero user impact. | Recommended |
| B: Roll out directly to 1% prod | None (GA Nov 1) | High: a failover bug pages oncall and drops customer RPCs. | Not recommended |

<!-- mdformat on -->
