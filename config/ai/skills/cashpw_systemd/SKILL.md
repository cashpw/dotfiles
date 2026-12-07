---
name: cashpw-systemd
description: >-
  Authors, audits, and debugs Linux user systemd timers, services, and transient
  processes on workstations. Use when scheduling user jobs, running daemons,
  configuring linger or failure alerts, or debugging crash-loops. Don't use for
  container units, agent timers, or automations.
---

# User systemd units and timers

Write, audit, and debug `systemd --user` units so background jobs fail loudly,
stay portable across hosts, and leave live sessions intact.

## Choose the right mechanism

-   Pair a `.timer` with a `Type=oneshot` `.service` for recurring or wall-clock
    jobs so failures surface cleanly instead of spinning in `Restart=always`
    loops.
-   Use a persistent `.service` only for continuous servers or listeners that
    hold sockets, watch events, or keep in-memory state.
-   Run `systemd-run --user` (`--scope` or `--on-active=`) for one-off detached
    processes or delayed checks that should vanish after exit.

## Pre-flight audit and safety

Inspect live user manager state before creating or editing units so you inherit
host conventions and catch broken or crash-looping units first.

```bash
loginctl show-user "$USER" -p Linger
systemctl --user --failed --no-pager
systemctl --user list-timers --all --no-pager
```

-   Ask the user before running `loginctl enable-linger "$USER"` when
    `Linger=no`, because user units stop on disconnect unless lingering is
    enabled.
-   Run detached background work with `systemd-run --user` and leave long-lived
    supervisor service restarts to the user, because restarting a parent
    supervisor kills every child shell in the same cgroup, including this
    session.
-   Isolate test installers and staging setups from live host units so teardown
    leaves active pollers and shared queues untouched (see
    [operations and testing details](references/operations-and-testing.md)).

## Unit design principles

### Timers and oneshot jobs

-   Set `TimeoutStartSec=` (for example: `5m`) on timer-triggered `Type=oneshot`
    services because `oneshot` defaults to `infinity`, letting one stalled
    invocation block all future timer ticks.
-   Match `Persistent=true` to recovery intent:
    -   Enable `Persistent=true` on syncs or maintenance jobs that should catch
        up after sleep or reboot.
    -   Omit it on time-of-day server starts so a late-night reboot does not
        launch daytime workloads.
-   Tune wakeups intentionally:
    -   Set `AccuracySec=1s` when exact cadence matters, because systemd
        coalesces timer wakeups into a default `1m` window.
    -   Use `RandomizedDelaySec=` instead on shared API or fleet pollers when
        spreading load matters more than exact tick timing.

### Daemons and failure alerts

-   Contain daemon crash-loops:
    -   Place `StartLimitIntervalSec=` and `StartLimitBurst=` in `[Unit]`,
        because systemd silently ignores start limits placed in `[Service]`.
    -   Pair start limits with exponential restart backoff, exclusions for fatal
        exit codes, and a bounded `TimeoutStopSec=` so broken daemons fail
        loudly without thrashing (see
        [unit patterns and templates](references/unit-patterns.md)).
-   Install a shared notifier unit (such as `unit-failure-notify@.service` in
    [unit patterns and templates](references/unit-patterns.md)) before wiring
    `OnFailure=` so unit crashes surface immediately.

### Paths, environment, and portability

-   Write `%h` instead of `/home/{username}` so shared units stay portable
    across hosts and usernames.
-   Set unit environments explicitly:
    -   Pass `PATH` (including `%h/.local/bin`) with `Environment=` because user
        managers skip shell rc files.
    -   Pass `XDG_*` variables only when overriding defaults or running tools
        that require explicit `XDG_*` values without XDG fallback.
-   Keep shared dotfiles portable across hosts:
    -   Add `Condition*=` guards (for example:
        `ConditionPathExistsGlob=/sys/class/power_supply/BAT*`,
        `ConditionFileIsExecutable=`) so missing hardware or optional binaries
        skip cleanly instead of failing, placing static host or hardware gates
        on both `.timer` and `.service` so mismatched hosts do not wake idle
        timers every tick.
    -   Target user session targets (`timers.target`, `default.target`,
        `graphical-session.target`) in `[Install]` because user managers do not
        activate system targets.
    -   Store non-unit XDG `.desktop` files under `~/.local/share/applications/`
        so desktop entries stay out of systemd directories.
    -   Check `.gitignore` or setup scripts before enabling units in a symlinked
        dotfiles checkout so new `.wants/` symlinks stay out of git.

### Expiring credentials and remote timezones

-   Perform unauthenticated local work and buffer remote writes on disk when
    background jobs rely on expiring auth tokens or SSO credentials, then flush
    on re-auth so overnight expiry does not drop work.
-   Specify an explicit IANA zone in wall-clock `OnCalendar=` schedules (for
    example: `America/Los_Angeles`) because remote workstations often run on
    UTC.

## Verify before and after enabling

Validate offline first and require empty combined output, because
`systemd-analyze --user verify` exits 0 while printing `"Unknown key"` section
warnings to stderr. For offline verification of `@.service` templates and unit
stubs gated to specific hosts, see
[operations and testing details](references/operations-and-testing.md).

```bash
systemd-analyze calendar "{calendar_spec}"
verify_out="$(systemd-analyze --user --man=no --generators=no verify ~/.config/systemd/user/{unit_file} 2>&1)" && test -z "$verify_out"
systemctl --user daemon-reload && systemctl --user enable --now {unit_name}
systemctl --user list-timers '{unit_name}*' --no-pager
journalctl --user -u {unit_name} -n 50 --no-pager
```

## References

-   Read [unit patterns and templates](references/unit-patterns.md) for
    `.timer`, `.service`, `@` template, daemon, `Condition*=`, `OnFailure=`, and
    `systemd-run --user` patterns and definitions ready to copy.
-   Read [operations and testing details](references/operations-and-testing.md)
    for isolated XDG offline testing, security score context, remote workstation
    caveats, credential Buffer & Sync, and test isolation.
