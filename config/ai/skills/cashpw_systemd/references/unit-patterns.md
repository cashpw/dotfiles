# Unit patterns and templates

`systemd --user` patterns ready to copy for `~/.config/systemd/user/` (for
example: `~/proj/dotfiles/config/systemd/user/` when using a symlinked dotfiles
repo). Replace `{snake_case}` placeholders.

Omit `After=network-online.target` in user units: `systemd --user` does not run
system network targets (`network-online.target` is `not-found`), so network jobs
should handle retries or connectivity checks inside the script instead.

## Periodic `Type=oneshot` timer and service

### Calendar timer (`{job_name}.timer`)

```text
[Unit]
Description=Run {job_description} on weekdays at 08:00 Pacific

[Timer]
# Pin an IANA timezone so host UTC defaults and DST shifts stay predictable.
OnCalendar=Mon..Fri *-*-* 08:00:00 America/Los_Angeles
# Catch up missed runs after sleep/reboot; omit for time-of-day server starts.
Persistent=true

[Install]
WantedBy=timers.target
```

Optional `[Timer]` adjustments:

-   Replace `OnCalendar=` with `OnBootSec=2min` and `OnUnitActiveSec=5min` for
    monotonic intervals.
-   Pick at most one wakeup tuning key: add `AccuracySec=1s` when exact cadence
    matters (default coalescing is `1m`), or add `RandomizedDelaySec=30s` on
    shared API or fleet pollers to spread load.

### Oneshot service (`{job_name}.service`)

```text
[Unit]
Description={job_description}
# Optional; requires unit-failure-notify@.service below.
OnFailure=unit-failure-notify@%n.service

[Service]
Type=oneshot
# Bound oneshot runtime: default is infinity, which blocks future timer ticks.
TimeoutStartSec=5m
# User managers skip shell rc files; pass PATH explicitly.
# Set XDG_* only when overriding defaults or running tools without XDG fallback.
Environment=PATH=%h/.local/bin:/usr/local/bin:/usr/bin:/bin
ExecStart=%h/.local/bin/{binary_name}
```

### Templated `@` variant (`{job_name}@.timer` + `{job_name}@.service`)

Instantiate multiple jobs sharing one contract with
`systemctl --user enable --now {job_name}@{instance}.timer`. Use `%i` (the
escaped, case-preserving instance name) for `ExecStart=` and hyphenated
`Description=` labels, and skip `%I` for dashed unit names because `%I` runs
`systemd-escape --unescape` and converts `-` to `/`.

Override these lines relative to `{job_name}.timer` and `{job_name}.service`
(prefer schedules such as `OnCalendar=hourly` or monotonic intervals over
`minutely` with `Persistent=true`):

```text
# {job_name}@.timer (override Description= / OnCalendar=)
Description=Run {job_description} (%i) hourly
OnCalendar=hourly

# {job_name}@.service (override Description= / ExecStart=)
Description={job_description} (%i)
ExecStart=%h/.local/bin/{binary_prefix}_%i
```

## Persistent daemon service (`{daemon_name}.service`)

Reserve continuous services for servers, socket listeners, or event watchers.

```text
[Unit]
Description={daemon_description}
# Rate limits belong in [Unit]; systemd silently ignores them inside [Service].
StartLimitIntervalSec=5m
StartLimitBurst=5
# Optional; requires unit-failure-notify@.service below.
OnFailure=unit-failure-notify@%n.service

[Service]
# Prefer exec over simple so binary launch failures surface before marking active.
Type=exec
Restart=always
# Exponential backoff prevents tight crash-loops from hammering local state/APIs.
# RestartMaxDelaySec= and RestartSteps= require systemd >= 254 (older distros
# such as Debian 12 or Ubuntu 22.04 emit "Unknown key" warnings).
RestartSec=1s
RestartMaxDelaySec=5m
RestartSteps=5
# Stop retrying on fatal config/auth exit codes.
RestartPreventExitStatus=2
# Bound graceful shutdown wait before SIGKILL.
TimeoutStopSec=30s
Environment=PATH=%h/.local/bin:/usr/local/bin:/usr/bin:/bin
EnvironmentFile=-%h/.config/{daemon_name}/env
ExecStart=%h/.local/bin/{daemon_binary}

[Install]
WantedBy=default.target
```

## Host gating (`Condition*=`) and user targets

Prefer `Condition*=` over `Assert*=`: failed `Condition*=` checks skip the unit
quietly (`ConditionResult=no`), whereas failed `Assert*=` checks mark the unit
`failed`.

Place static host or hardware gates (`ConditionHost=`,
`ConditionPathExistsGlob=/sys/class/power_supply/BAT*`) on both `.timer` and
`.service` so mismatched hosts do not wake idle timers every tick. Place
`ConditionFileIsExecutable=` only in `.service` for optional binaries that may
be installed dynamically.

Condition directive          | Common use case
---------------------------- | ----------------------------------------------
`ConditionHost=`             | Target or exclude hostnames (`!{hostname}`)
`ConditionPathExistsGlob=`   | Gate hardware (`/sys/class/power_supply/BAT*`)
`ConditionPathIsDirectory=`  | Require mount or repo path (`%h/{dir}`)
`ConditionFileIsExecutable=` | Gate optional tools (`%h/.local/bin/{tool}`)

In `[Install]`, set `WantedBy=` to user targets (`timers.target`,
`default.target`, `graphical-session.target`) rather than system targets like
`multi-user.target` because user managers do not activate system targets. Check
`.gitignore` or setup scripts before creating `.wants/` symlinks inside
git-tracked dotfiles.

## Shared `OnFailure=` alerter and `systemd-run --user`

### Shared notifier (`unit-failure-notify@.service`)

Install `unit-failure-notify@.service` before referencing it in `OnFailure=`,
and omit `OnFailure=` inside the notifier itself to avoid recursive loops.

```text
[Unit]
Description=Send alert when %i fails

[Service]
Type=oneshot
TimeoutStartSec=30s
ExecStart=%h/.local/bin/{notify_script} %i
```

Using `OnFailure=unit-failure-notify@%n.service` passes the full unit name (for
example: `disk-usage-alert.service` or `my-poller@inst.service`) into `%i`,
preserving hyphens cleanly so `journalctl --user -u "$1"` works directly.

### Ephemeral `systemd-run --user` recipes

Use transient units when an agent or shell needs a process decoupled from
long-lived supervisor services (such as `your-hub.service`) without writing
permanent unit files:

```bash
# Detached scope: runs inline, outlives supervisor restarts, vanishes on exit.
systemd-run --user --scope --collect --unit={unit_name} -- {command} {args}

# Delayed one-shot timer with accurate wakeup and cgroup resource bounds.
systemd-run --user --unit={unit_name} \
  --on-active=5m \
  --timer-property=AccuracySec=1s \
  --same-dir --collect \
  -E PATH -E SSH_AUTH_SOCK \
  -p MemoryMax=4G -p RuntimeMaxSec=30m \
  -- {command} {args}
```

Omit `--collect` when you need to inspect a failed unit's exit status before
calling `systemctl --user reset-failed`. Pass `-E {env_var}` explicitly because
`systemd --user` strips interactive environment variables (`PATH`,
`SSH_AUTH_SOCK`, `DISPLAY`, `WAYLAND_DISPLAY`).
