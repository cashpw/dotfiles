---
trigger: model_decision
description: >-
  Use before calling the schedule tool for one-shot timers or recurring checks
  on long-running builds, tests, subagents, or remote jobs. Skip for Linux
  systemd timers (use cashpw-systemd).
---

<timers>

-   **Verify startup early**: For long-running operations, start with a short
    initial timer (e.g., a few minutes) to catch early setup failures.
-   **Check history first**: Base wait times on Sponge, Test Fusion,
    Borg/XManager, or earlier session runs rather than guessing.
-   **Aim slightly optimistic**: Set timers slightly shorter than typical
    duration to catch completions promptly without extra wakeups.
-   **Cancel early**: Set `TimerCondition` (`'any'` or sender ID) for background
    tasks and subagents.
-   **Adjust on wakeup**: If still healthy on wakeup, inspect state/logs and
    adjust to remaining work (no tight polling).

</timers>
