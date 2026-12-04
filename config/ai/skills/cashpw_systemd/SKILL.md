---
name: cashpw-systemd
description: >-
  Authors, audits, and debugs Linux user systemd timers, services, and transient
  processes on Cloudtops and workstations. Use when scheduling user jobs,
  running daemons, configuring linger or failure alerts, or debugging
  crash-loops. Don't use for Capsule units, Jetski timers, or automations.
---

# User Systemd Units and Timers

Write, audit, and debug `systemd --user` units so background jobs fail loudly,
stay portable across hosts, and leave live sessions intact.

## Choose the Right Mechanism

-   **Recurring or wall-clock job**: Pair a `.timer` with a `Type=oneshot`
    `.service` so failures surface cleanly instead of spinning in
    `Restart=always` loops.
-   **Continuous server or listener**: Use a persistent `.service` only when the
    process holds sockets, watches events, or keeps in-memory state.
-   **One-off detached process**: Run `systemd-run --user` (`--scope` or
    `--on-active=`) for temporary jobs or delayed checks that should vanish
    after exit.

## Pre-Flight Audit and Safety

Inspect live user manager state before creating or editing units so you inherit
host conventions and catch broken or crash-looping units first.

```bash
loginctl show-user "$USER" -p Linger
systemctl --user --failed --no-pager
systemctl --user list-timers --all --no-pager
```

-   **Verify linger before expecting background survival**: If `Linger=no`, ask
    the user before running `loginctl enable-linger "$USER"`, because user units
    stop on disconnect unless lingering is enabled.
-   **Isolate `jetski-hub.service`**: Run detached background work with
    `systemd-run --user` and leave `jetski-hub.service` restarts to the user,
    because hub restarts kill all in-cgroup child shells including this session.
-   **Isolate installer tests and staging setups**: Keep test installers and
    staging setups isolated from live host units so teardown leaves active
    pollers and shared queues untouched (see
    [operations and testing details](references/operations-and-testing.md)).

## Unit Design Principles

-   **Bound `Type=oneshot` runs**: Set `TimeoutStartSec=` (e.g., `5m`) on
    timer-triggered services because `oneshot` defaults to `infinity`, letting
    one stalled invocation block all future timer ticks.
-   **Match `Persistent=true` to recovery intent**:
    -   Enable `Persistent=true` on syncs or maintenance jobs that should catch
        up after sleep or reboot.
    -   Omit it on time-of-day server starts so a late-night reboot does not
        launch daytime workloads.
-   **Tune wakeups intentionally**:
    -   Set `AccuracySec=1s` when exact cadence matters, because systemd
        coalesces timer wakeups into a default `1m` window.
    -   Use `RandomizedDelaySec=` instead on shared API or fleet pollers when
        spreading load matters more than exact tick timing.
-   **Contain daemon crash-loops**:
    -   Place `StartLimitIntervalSec=` and `StartLimitBurst=` in `[Unit]`,
        because systemd silently ignores start limits placed in `[Service]`.
    -   Pair start limits with exponential restart backoff, fatal-exit
        exclusions, and a bounded `TimeoutStopSec=` so broken daemons fail
        loudly without thrashing (see
        [unit patterns and templates](references/unit-patterns.md)).
-   **Use `%h` for home paths**: Write `%h` instead of `/home/{username}` so
    shared units stay portable across hosts and usernames.
-   **Set unit environments explicitly**:
    -   Pass `PATH` (including `%h/.local/bin`) with `Environment=` because user
        managers skip shell rc files.
    -   Pass `XDG_*` variables only when overriding defaults or running tools
        that require explicit `XDG_*` values without XDG fallback.
-   **Keep shared dotfiles portable**:
    -   Use `Condition*=` guards (e.g.,
        `ConditionPathExistsGlob=/sys/class/power_supply/BAT*`,
        `ConditionFileIsExecutable=`) so missing hardware or optional binaries
        skip cleanly instead of failing.
    -   Place static host or hardware gates on **both** `.timer` and `.service`
        so mismatched hosts do not wake idle timers every tick.
    -   Target user session targets (`timers.target`, `default.target`,
        `graphical-session.target`) in `[Install]` because user managers do not
        activate system targets.
    -   Store non-unit XDG `.desktop` files under `~/.local/share/applications/`
        so desktop entries stay out of systemd directories.
    -   Check `.gitignore` or setup scripts before enabling units in a symlinked
        dotfiles checkout so new `.wants/` symlinks stay out of git.
-   **Alert loudly with `OnFailure=`**: Install a shared notifier unit (such as
    `unit-failure-notify@.service` in
    [unit patterns and templates](references/unit-patterns.md)) before wiring
    `OnFailure=` so unit crashes surface immediately.
-   **Buffer work across credential expiry**: Perform unauthenticated local work
    and buffer remote writes on disk when background jobs rely on expiring
    credentials (such as `gcert`), then flush on re-auth so overnight expiry
    does not drop work.
-   **Pin remote calendar timezones**: Specify an explicit IANA zone in
    wall-clock `OnCalendar=` schedules (e.g., `America/Los_Angeles`) because
    remote workstations often run on UTC.

## Verify Before and After Enabling

Validate offline first and require **empty combined output**, because
`systemd-analyze --user verify` exits `0` while printing `"Unknown key"` section
warnings to stderr. For offline `@.service` template and host-gated unit stub
verification, see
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
    copy-ready `.timer`, `.service`, `@` template, daemon, `Condition*=`,
    `OnFailure=`, and `systemd-run --user` definitions.
-   Read
    [operations and testing details](references/operations-and-testing.md) for
    isolated `XDG` offline testing, security score context, remote workstation
    caveats, credential Buffer & Sync, and test isolation.
