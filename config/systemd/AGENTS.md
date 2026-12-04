# Systemd User Configuration Guidelines

Invariants for `config/systemd/user/` (symlinked directly to `~/.config/systemd`
across personal and work Linux hosts).

## Unit Authoring Rules

-   **Use `%h` over hardcoded home paths**: Hardcoding `/home/{username}` breaks
    across machines with different usernames or home directories.
-   **Set unit environments explicitly**:
    -   Pass `PATH` (including `%h/.local/bin`) with `Environment=` because user
        managers skip shell rc files.
    -   Pass `XDG_*` variables only when overriding defaults or running tools
        without XDG fallback.
-   **Target user session targets in `[Install]`**: Use `default.target`,
    `timers.target`, or `graphical-session.target` because user managers never
    activate system targets such as `multi-user.target`.
-   **Omit `After=network-online.target` in user units**: User managers lack
    system network targets (`network-online.target` is `not-found`), so handle
    network retries inside scripts instead.
-   **Gate host-specific units with `Condition*=`**:
    -   Place static host, hardware, or optional-per-host binary gates (e.g.,
        `ConditionPathExistsGlob=/sys/class/power_supply/BAT*`,
        `ConditionHost=`, or `ConditionFileIsExecutable=` when machines
        sharing synced dotfiles do not install the binary) on **both** `.timer`
        and `.service` so timers stay idle where absent.
    -   Reserve `.service`-only `ConditionFileIsExecutable=` for binaries that
        may be installed or removed transiently on the same host without
        re-enabling the timer.
-   **Pair periodic jobs with `.timer` and `Type=oneshot`**: Set a bounded
    `TimeoutStartSec=` because `oneshot` defaults to `infinity`, letting a
    stalled run block future ticks instead of failing cleanly.
-   **Keep continuous daemon rate limits in `[Unit]`**: Reserve persistent
    services for event watchers or listeners and put `StartLimitIntervalSec=`
    and `StartLimitBurst=` in `[Unit]`, because systemd silently ignores them in
    `[Service]`.
-   **Keep new `*.wants/` symlinks out of git**: Check `.gitignore` or
    `.git/info/exclude` before enabling units so new `*.wants/` symlinks stay
    out of git, because `systemctl --user enable` embeds host-local paths.
-   **Store XDG `.desktop` files under `~/.local/share/applications/`**: Keep
    non-unit desktop entries out of `config/systemd/user/` so systemd does not
    try to load them.

## Verification

Verify every edited unit before committing and require **empty combined stdout
and stderr** (since section warnings such as `"Unknown key"` exit `0`):

```bash
verify_out="$(systemd-analyze --user --man=no --generators=no verify config/systemd/user/{unit_file} 2>&1)" && test -z "$verify_out"
systemd-analyze calendar "{calendar_spec}"
```

When verifying host-gated units or `@.service` templates (which instantiate
`@test_instance.service`) whose `ExecStart=` binary is absent on the editing
host, stage `.timer` and `.service` files plus `0755` stub executables under a
temporary `HOME="$(mktemp -d)"` (`$HOME/.config/systemd/user/` and
`$HOME/.local/bin/`) and clean up on exit.
