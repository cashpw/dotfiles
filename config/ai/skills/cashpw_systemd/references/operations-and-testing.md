# Operations, Debugging, and Testing

## Isolated Offline Verification and Security Checks

### Isolated Offline `XDG` Verification

`systemd-analyze verify` instantiates `@.service` templates with `test_instance`
and checks `ExecStart=` executability even on host-gated units. When validating
units on a host without target binaries or live unit links, stage `.timer` and
`.service` files together under `"$tmp_dir/.config/systemd/user/"`, create
`0755` stubs under `"$tmp_dir/.local/bin/"`, and require empty combined `2>&1`
output:

```bash
tmp_dir="$(mktemp -d)"
trap 'rm -rf "$tmp_dir"' EXIT
mkdir -p "$tmp_dir/.local/bin" "$tmp_dir/.config/systemd/user"
printf '#!/bin/sh\nexit 0\n' > "$tmp_dir/.local/bin/{binary_name}"
# For @.service templates, verify instantiates @test_instance.service:
printf '#!/bin/sh\nexit 0\n' > "$tmp_dir/.local/bin/{binary_prefix}_test_instance"
chmod 0755 "$tmp_dir/.local/bin/"*
# Copy both .timer and .service together (plus any OnFailure= target).
cp {unit_dir}/{unit_name}.* "$tmp_dir/.config/systemd/user/"

verify_out="$(HOME="$tmp_dir" XDG_RUNTIME_DIR="$tmp_dir" \
  XDG_CONFIG_HOME="$tmp_dir/.config" TMPDIR="$tmp_dir" PATH="/usr/bin:/bin" \
  systemd-analyze --user --man=no --generators=no verify \
  "$tmp_dir/.config/systemd/user/{unit_file}" 2>&1)"
test -z "$verify_out" || { printf '%s\n' "$verify_out" >&2; exit 1; }
```

### Reset and Security Checks

```bash
# Clear failed state after fixing a broken unit or removing a stale transient unit.
systemctl --user reset-failed {unit_name}

# Optional sandbox audit (pass --offline=true plus file path for unloaded units).
systemd-analyze --user security --offline=true "$PWD/{unit_file}"
```

-   **Loaded vs. unloaded units**: `systemd-analyze --user security {unit_name}`
    requires a loaded unit (unloaded names print `Unit ... not found.` and exit
    `0`); pass `--offline=true` with a unit file path before enabling.
-   **Expected exposure scores**: Healthy user units typically score
    `9.6`–`9.8 UNSAFE` because root sandboxing directives such as `DynamicUser=`
    do not apply under unprivileged user managers.
-   **`ProtectHome=` scope**: `ProtectHome=` restricts `/home`, `/root`, and
    `/run/user`; keep it unset or `false` when reading `%h` under `/home` or
    custom home directories.

## Remote Workstation Operational Patterns

-   **Workstation uptime limits**: Remote developer workstations may suspend
    when idle or reboot during routine maintenance windows. Deploy
    production-critical workloads on dedicated servers rather than workstation
    user units.
-   **Expiring credentials ("Buffer & Sync" pattern)**: Background timers cannot
    complete interactive authentication (such as touching a security key when
    `gcert` or SSO credentials expire), so run unauthenticated local work
    immediately, buffer pending remote writes on disk, and drain buffered
    updates on a periodic auth-checked sync (alerting on prolonged expiry).
-   **Independent hub watchers**: Keep hub health monitors or scheduled watchers
    in standalone `systemd --user` units outside `jetski-hub.service` so hub
    restarts do not terminate the watcher.
-   **Test and staging isolation**: Isolate installer tests and staging runs
    from live host units (for example, skipping live timer setup or pausing
    matching host timers) so teardown leaves active pollers and shared queues
    untouched.
