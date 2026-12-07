---
trigger: model_decision
description: >-
  Use before calling the schedule tool for one-shot timers or recurring checks
  on long-running builds, tests, subagents, or remote jobs. Skip for Linux
  systemd timers (use cashpw-systemd).
---

<timers>

-   Start long-running operations with a short initial timer (for example: a few
    minutes) to catch early setup failures.
-   Base wait times on CI history, job metrics, or earlier session runs rather
    than guessing.
-   Set timers slightly shorter than the typical duration to catch completions
    promptly without extra wakeups.
-   Set `TimerCondition` (`'any'` or sender ID) for background tasks and
    subagents so timers cancel early on completion.
-   Inspect job state and logs on wakeup before scheduling again:
    -   Set the next timer for the estimated remaining work instead of tight
        polling when the job is still healthy.

</timers>
