# Personal User Systemd Units

Personal `systemd --user` configuration symlinked by dotbot from `~/.config/systemd` to `~/proj/dotfiles/config/systemd`. See [AGENTS.md](AGENTS.md) for unit authoring conventions.

## Tracked Units

### Timers and Oneshot Services

| Timer | Service | Schedule | Command |
| :--- | :--- | :--- | :--- |
| `disk-usage-alert.timer` | `disk-usage-alert.service` | `OnBootSec=2min`, `OnUnitActiveSec=5min` | `%h/.scripts/disk/disk-usage-alert.sh` |
| `emacs-hang-watchdog.timer` | `emacs-hang-watchdog.service` | `OnBootSec=2min`, `OnUnitActiveSec=60s` | `/usr/bin/python3 -B %h/.scripts/utility/emacs-hang-dump.py --watchdog` |
| `low-battery-notifier.timer` | `low-battery-notifier.service` | `OnBootSec=1min`, `OnUnitActiveSec=1min` | `%h/.scripts/battery/low-battery-alert.sh` |

### Persistent and Session Services

| Unit | Type / Restart | Target | Purpose |
| :--- | :--- | :--- | :--- |
| `cashbweaver-gdrive.service` | `simple`, `Restart=always` (`10s`) | `default.target` | Mounts `cashbweaver-gdrive:` via `rclone` at `/mnt/cashbweaver-gdrive` |
| `emacs.service` | `forking`, `Restart=on-failure` | `default.target` | Runs `/usr/bin/emacs --daemon` with keyring `SSH_AUTH_SOCK` |
| `input-remapper.service` | `dbus`, `Requires=dbus.service` | `default.target` | Headless `input-remapper-service` keycode daemon |
| `mail-sync.service` | `Restart=always`, `RestartSec=5m` | `default.target` | Syncs mail via `sync_cashbweaver_gmail_email.sh` |
| `redshift.service` | `Restart=always` | `graphical-session.target` | Display color temperature daemon |
| `redshift-gtk.service` | `Restart=always` | `graphical-session.target` | Display color temperature tray UI |
| `tmx2.service` | `oneshot`, `RemainAfterExit=yes` | `default.target` | Starts and stops the `default` `tmx2` session |
| `voxtype.service` | `simple`, `Restart=on-failure` (`5s`) | `graphical-session.target` | Runs `%h/.local/bin/voxtype --no-hotkey daemon` |

### Mounts

-   `mnt-qnap.mount` and `mnt-qnap.automount`: `fuse.sshfs` mount and automount for `/mnt/qnap` (`WantedBy=multi-user.target`).

### `.wants/` Links and `.gitignore`

-   `config/systemd/user/*.wants/` is ignored in `.gitignore` so per-host enablement symlinks stay out of git.
-   `.git/info/exclude` excludes host-specific unit files installed directly into `~/.config/systemd/user/`.

## Inspecting and Verifying Units

Browse units and logs interactively with `sysu` (`~/.scripts/utility/systemd_user_tui.sh`, using `fzf`), or inspect units directly:

```bash
systemctl --user --failed --no-pager
systemctl --user list-timers --all --no-pager
systemctl --user status <unit> --no-pager
journalctl --user -u <unit> -n 50 --no-pager
verify_out="$(systemd-analyze --user --man=no --generators=no verify ~/.config/systemd/user/<unit> 2>&1)" && test -z "$verify_out"
```
