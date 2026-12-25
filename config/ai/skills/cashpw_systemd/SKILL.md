---
name: cashpw-systemd
description: >-
  Authors, audits, and debugs Linux user systemd timers, services, and transient
  processes on workstations. Use when scheduling user jobs, running daemons,
  configuring linger or failure alerts, or debugging crash-loops. Don't use for
  container units, agent timers, or automations.
---

# User systemd units and timers

Author, audit, and debug `systemd --user` units so jobs fail loudly, stay
portable across hosts, and leave live sessions intact.

## Mechanism choice and pre-flight

-   Choose the lightest unit mechanism for the workload:
    -   Use `.timer` + `Type=oneshot` `.service` for recurring or wall-clock
        jobs (avoid `Restart=always` spin loops).
    -   Use a persistent `.service` only for servers, sockets, or event
        watchers.
    -   Use `systemd-run --user` (`--scope` or `--on-active=`) for detached
        ephemeral runs or delayed checks.
-   Audit live state first:

```bash
loginctl show-user "$USER" -p Linger
systemctl --user --failed --no-pager
systemctl --user list-timers --all --no-pager
```

-   Ask before `loginctl enable-linger "$USER"` when `Linger=no` (units stop on
    disconnect without lingering).
-   Leave parent supervisor restarts to the user (kills child shells in the same
    cgroup, including this session); run hub watchers in standalone
    `systemd --user` units outside the supervisor.
-   Isolate installer tests and staging setups (skip live timer setup or pause
    matching host timers) so teardown spares live pollers and queues.

## Unit design traps

### Timers, oneshot jobs, and `@` templates

-   Omit `After=network-online.target` (`not-found` in `systemd --user`); handle
    retries or connectivity checks in the script.
-   Set `TimeoutStartSec=` (for example: `5m`) on timer `Type=oneshot` services
    (default `infinity` lets one stall block future ticks).
-   Choose calendar or monotonic schedules cleanly:
    -   Pin an IANA timezone in wall-clock `OnCalendar=` (for example:
        `America/Los_Angeles`) because remote hosts often run UTC.
    -   Use `OnBootSec=` and `OnUnitActiveSec=` instead of `OnCalendar=` for
        monotonic intervals (for example: `OnBootSec=2min` and
        `OnUnitActiveSec=5min`).
-   Use `Persistent=true` on catch-up sync or maintenance jobs; omit it on
    time-of-day server starts so late-night reboots skip daytime workloads.
-   Pick at most one wakeup key: `AccuracySec=1s` for exact cadence (default
    `1m` coalescing) or `RandomizedDelaySec=` to spread poller load.
-   Follow `@` template naming and scheduling rules:
    -   Use `%i` (escaped, case-preserving) for `ExecStart=` and hyphenated
        labels; skip `%I` on dashed names (unescapes `-` to `/`).
    -   Prefer `OnCalendar=hourly` or monotonic intervals over `minutely` with
        `Persistent=true`, and instantiate via
        `systemctl --user enable --now {job_name}@{instance}.timer`.

### Daemons and failure alerts

-   Put `StartLimitIntervalSec=` and `StartLimitBurst=` in `[Unit]` (silently
    ignored in `[Service]`).
-   Prefer `Type=exec` over `simple` so binary launch errors surface before
    marking active.
-   Pair `Restart=always` with backoff (`RestartSec=`, `RestartMaxDelaySec=`,
    `RestartSteps=`), `RestartPreventExitStatus=`, and `TimeoutStopSec=`:
    -   `RestartMaxDelaySec=` and `RestartSteps=` require systemd >= 254 and
        emit `"Unknown key"` warnings on Debian 12 / Ubuntu 22.04.
-   Install shared `unit-failure-notify@.service` (`Type=oneshot`, no
    `OnFailure=` inside itself) before wiring
    `OnFailure=unit-failure-notify@%n.service` (`%n` preserves hyphens in `%i`
    for `journalctl --user -u "$1"`).

### Paths, environment, portability, and `systemd-run`

-   Use `%h` instead of hardcoded `/home/{username}` paths.
-   Set `Environment=PATH=%h/.local/bin:/usr/local/bin:/usr/bin:/bin` because
    user managers skip shell rc files.
-   Load optional env files with the `-` prefix
    (`EnvironmentFile=-%h/.config/{daemon_name}/env`); omitting `-` fails unit
    startup when the file is absent.
-   Set `XDG_*` only when overriding defaults or running tools lacking XDG
    fallback.
-   Prefer `Condition*=` (`ConditionHost=`, `ConditionHost=!{hostname}` to
    exclude a host, `ConditionPathExistsGlob=/sys/class/power_supply/BAT*`,
    `ConditionPathIsDirectory=`, `ConditionFileIsExecutable=`) over `Assert*=`
    (`ConditionResult=no` skips quietly vs. `failed`):
    -   Put static host and hardware gates on both `.timer` and `.service`.
    -   Put `ConditionFileIsExecutable=` on `.service` only.
-   Target user targets (`timers.target`, `default.target`,
    `graphical-session.target`) in `[Install]`, not `multi-user.target`.
-   Keep `.desktop` files under `~/.local/share/applications/`.
-   Check `.gitignore` before creating `.wants/` symlinks in git-tracked
    dotfiles.
-   Configure `systemd-run --user` explicitly because user managers strip
    interactive environments:
    -   Pass `-E PATH -E SSH_AUTH_SOCK` (plus `DISPLAY` or `WAYLAND_DISPLAY` as
        needed), `--unit={unit_name}` for a stable unit name, and `--same-dir`
        when the command relies on the current working directory.
    -   Use `--scope --collect` for detached inline runs, or `--on-active=` with
        `--timer-property=AccuracySec=1s` and `-p MemoryMax=` / `RuntimeMaxSec=`
        for delayed runs.
    -   Omit `--collect` when you need to inspect a failed exit status before
        running `systemctl --user reset-failed`.
-   Handle expiring auth or SSO with Buffer & Sync (run local work now, buffer
    remote writes on disk, drain on a periodic auth-checked sync).
-   Run production workloads on dedicated servers, not workstations.

## Offline verification and security traps

`systemd-analyze --user verify` exits 0 even with `"Unknown key"` warnings on
stderr, instantiates `@.service` as `@test_instance.service`, and checks
`ExecStart=` even on gated hosts. Require empty `2>&1` output, staging isolated
XDG stubs when binaries or live links are absent:

```bash
systemd-analyze calendar "{calendar_spec}"
tmp_dir="$(mktemp -d)"; trap 'rm -rf "$tmp_dir"' EXIT
mkdir -p "$tmp_dir/.local/bin" "$tmp_dir/.config/systemd/user"
# For @ templates, create {prefix}_test_instance instead of {binary_name}.
printf '#!/bin/sh\nexit 0\n' > "$tmp_dir/.local/bin/{binary_name}"
chmod 0755 "$tmp_dir/.local/bin/"*
cp {unit_dir}/{unit_name}.* "$tmp_dir/.config/systemd/user/" # plus OnFailure= target
verify_out="$(HOME="$tmp_dir" XDG_RUNTIME_DIR="$tmp_dir" XDG_CONFIG_HOME="$tmp_dir/.config" \
  TMPDIR="$tmp_dir" PATH="/usr/bin:/bin" systemd-analyze --user --man=no --generators=no \
  verify "$tmp_dir/.config/systemd/user/{unit_file}" 2>&1)"
test -z "$verify_out" || { printf '%s\n' "$verify_out" >&2; exit 1; }
```

-   Enable and inspect:
    -   `systemctl --user daemon-reload && systemctl --user enable --now
        {unit_name}`
    -   `systemctl --user list-timers '{unit_name}*' --no-pager`
    -   `journalctl --user -u {unit_name} -n 50 --no-pager`
    -   `systemctl --user reset-failed {unit_name}`
-   Audit security with
    `systemd-analyze --user security --offline=true "$PWD/{unit_file}"`:
    -   Pass `--offline=true` and an explicit path for unloaded units (otherwise
        it prints `Unit ... not found.` and exits 0).
    -   Expect healthy user units to score 9.6-9.8 UNSAFE (`DynamicUser=` does
        not apply to user managers).
    -   Keep `ProtectHome=` unset or `false` when reading `%h` under `/home` or
        custom homes (it restricts `/home`, `/root`, and `/run/user`).
