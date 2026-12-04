# Non-Technical and Leadership Writing

Use this guide when writing for product managers (PMs), engineering managers
(EMs), technical program managers (TPMs), and directors across Google Docs, 1-2
pagers, Project or Milestone tracking bugs, status updates, and leadership Chat
pings.

## Reader Focus and Outcomes

-   **Answer the leadership question**: Address what user or business problem
    this solves, the schedule or reliability risk, real trade-offs, and what
    decision or unblock is needed (by when).
-   **Focus on outcomes, not plumbing**: Frame changes around user impact, cost,
    reliability, and dates; leave schemas, flags, and internal component names
    out unless a hard external constraint forces a scope or timeline trade-off.
-   **Zero internal code identifiers**: Replace code classes, structs, fields,
    protos, and filenames with plain domain roles (*"the offline routing
    fallback"*, *"the billing checker"*). Backtick only a user-visible flag or
    exact error string when a human must recognize or type that literal token
    (`DEADLINE_EXCEEDED`), keeping environments, status numbers, and products
    unbackticked.
-   **Schedule and rollout clarity**: Quantify delivery using P50-P90 bounds,
    and distinguish "code complete" (checked in) from "rolled out" (serving live
    traffic).

## Scannable Mobile Layout

Design executive docs and updates so a manager reading on a phone between
meetings gets the ask, status, metrics, and trade-offs in under 60 seconds:

-   **Top metadata block**: List Author, Status (Draft, In Review, or Approved),
    Last Updated, and Approvers in a few short lines.
-   **Decision Needed callout**: Place the exact decision, owner, deadline, and
    impact if missed right below the title in 1 or 2 plain sentences (using a
    simple top callout box when styling in Google Docs).
-   **Compact KPI or status table**: Replace narrative history with 1-2 line
    cells covering **Metric / Milestone**, **Target**, **Current**, and **Delta
    vs. Target** (or **Status** `ON TRACK`, `AT RISK`, `BLOCKED` when
    categorical), stating units once in column headers, right-aligning numbers,
    and leaving metric values unbackticked, with clean pinned header rows and
    subtle status highlighting when rendered in Google Docs.
-   **2D options table**: Compare choices across **Option**, **Schedule
    Impact**, **Risk**, and **Recommendation**, marking the preferred row as
    **Recommended**.
-   **Clean Markdown source and flat lists**: Keep lists and status updates
    flat, keep headings free of decorative emojis, and avoid raw HTML tags
    (including `<details>`) or `[^id]` footnotes in Google Docs drafts; keep
    decisive numbers inline and move supporting links, deep dives, or agent
    details to a bottom section or separate Google Docs doc/tab (one topic per
    block).

### Example: Decision and Escalation Memo

> **Decision Needed by Oct 20:** Approve **Option A** (add a 2-week shadow stage
> in us-central1 before global rollout), shifting GA from Nov 1 to Nov 15.
>
> Last week's canary in autopush caught a 12ms p99 latency regression on
> payloads over 1MB (b/123456). We fixed the buffer copy in cl/987654, but
> autopush traffic does not exercise multi-cluster failover. Running 2 weeks of
> dark traffic in us-central1 verifies failover at production QPS before
> customer traffic hits it.

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

| Option | Schedule Impact | Risk | Recommendation |
| :--- | :--- | :--- | :--- |
| **A: 2-week shadow in us-central1** | +2 weeks (GA Nov 15) | Low: catches failover bugs with zero user impact. | **Recommended** |
| **B: Roll out directly to 1% prod** | None (GA Nov 1) | High: a failover bug pages oncall and drops customer RPCs. | Not recommended |

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->
