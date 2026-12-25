# Personal Doom Emacs Debugging Guide

Troubleshooting reference for headless Doom verification, Org Agenda buffer safety, `use-package!` deferral, batch byte-compilation, and Emacs hang capture and recovery.

## Isolated Headless Daemon Verification

Use an isolated daemon when diagnosing startup errors that do not reproduce in `--batch`, inspecting live Org Agenda formatting or AST hooks, or verifying full personal + `~/.config/doom-local/` loading without disturbing an active Emacs server.

1.  Pick a unique socket name (for example `doom-verify-$$`) so `emacsclient` never touches your main editing daemon.
2.  Start the headless daemon with a valid `TERM` (inside `tmux` if you want an interactive PTY) and query it via `emacsclient --socket-name`:

```bash
SOCK="doom-verify-$$"
TERM=xterm-256color emacs --daemon="$SOCK"

# Confirm server readiness
emacsclient --socket-name "$SOCK" --eval 't'

# Evaluate targeted diagnostic checks
emacsclient --socket-name "$SOCK" --eval '(list (bound-and-true-p cashpw/personal-config-loaded-p) (locate-library "ox-hugo") (fboundp (quote cashpw-blog-publish)))'

# Audit *Messages* and *Warnings* for startup errors or AST warnings
emacsclient --socket-name "$SOCK" --eval '(with-current-buffer "*Messages*" (buffer-string))'
emacsclient --socket-name "$SOCK" --eval '(when (get-buffer "*Warnings*") (with-current-buffer "*Warnings*" (buffer-string)))'

# Always shut down cleanly to avoid orphan processes
emacsclient --socket-name "$SOCK" --eval '(kill-emacs)'
```

## Org Agenda Buffer-Safety (`org-element-at-point` Warnings)

-   **Cause**: Org Agenda aggregates entries from multiple buffer types, including non-Org sources such as diary buffers. Custom helpers run from `org-agenda-prefix-format` or `org-agenda-cmp-user-defined` evaluate in the source item's buffer; calling `org-entry-get`, `org-entry-properties`, or `org-get-tags` outside `org-mode` invokes `org-element-at-point`.
-   **Failure**: Opening the agenda emits `Warning (org-element): 'org-element-at-point' cannot be used in non-Org buffer`.
-   **Rule**:
    1.  Guard every agenda formatting or sorting helper with `(derived-mode-p 'org-mode)` and return a safe default spacer or fallback when false:

        ```elisp
        (defun cashpw/org-agenda-icon ()
          (if (not (derived-mode-p 'org-mode))
              "  "
            (let ((properties (org-entry-properties (point))))
              ...)))
        ```

    2.  Check `~/.config/doom-local/` if a personal fix appears ignored: functions redefined in `config-local.el` load after `config-personal.el` and shadow personal definitions.

## `use-package!` Deferral and Void-Function Errors

-   **Cause**: `use-package-always-defer` is `nil` in this Doom setup, so bare `use-package!` blocks load eagerly at startup unless they specify `:defer`, `:after`, `:commands`, `:hook`, or `:mode`. Conversely, calling a function defined inside an `(after! <pkg> ...)` or `:after`-deferred block before `<pkg>` loads fails.
-   **Failure**: Startup or interactive keybinding eval raises `Symbol's function definition is void`, or omitted deferral adds seconds to startup.
-   **Rule**: Put top-level interactive entrypoints outside `(after! ...)` (using explicit `require` inside the command) and add `:commands`/`:hook`/`:mode`/`:after` deferral to non-critical packages:

```elisp
(use-package! scheduled-alert
  :config
  (scheduled-alert-cancel-all))
```

## Batch Byte-Compilation False Positives

-   **Cause**: Running plain `emacs --batch -f batch-byte-compile` on tangled Doom files (`config-personal.el`) evaluates Doom macros such as `map!` without Doom's macro environment loaded.
-   **Failure**: Emits false positives such as `Wrong type argument: proper-list-p, ("d" . "agenDa")`.
-   **Rule**:
    -   Verify tangled Doom configs with `TERM=dumb ~/.config/emacs/bin/doom -! --pager cat sync` and `doom -! --pager cat doctor`, plus an isolated daemon check when needed.
    -   Reserve plain batch byte-compilation with `byte-compile-error-on-warn t` for standalone libraries under `lisp/*.el` (and delete any generated `.elc` files afterward so stale bytecode is never committed).

## Capturing and recovering from Emacs hangs

Hang diagnostics split into read-only inspection (`--status`, `--inspect`), a
strictly passive background watchdog (native stack and open files only, never
interrupting live buffers), and opt-in manual `SIGUSR2` capture or unwind
commands wired to `lisp/cashpw-hang-debug.el`.

### Quick commands

-   `emacs-hang-dump --status`: read-only overview of live Emacs health (3s
    timeout probe, no `-a`), watchdog state and last 3 log lines, recent crash
    or restart indicators, and the newest 10 bundles
-   `emacs-hang-dump --inspect [latest|<bundle>]`: read-only printout of
    `summary.txt` (synthesizes on the fly without writing when missing)
-   `emacs-hang-dump` (or `emacs-hang-dump --passive`): capture native stack,
    open files, metadata, and `summary.txt` without signaling Emacs
-   `emacs-hang-dump --lisp`: run passive capture first, then arm
    `.req-<pid>.json` and send `SIGUSR2` so Emacs dumps its Lisp backtrace via
    hook-free `mapbacktrace` and resumes
-   `emacs-unstuck` (alias for `emacs-hang-dump --recover`): run `--lisp`, then
    invoke `(top-level)` after dumping (aborts active Lisp commands and timers)
-   `emacs-hang-dump --pid <PID>` or `--socket <path>`: target a specific Emacs
    process or named server socket instead of the default daemon

### Read-only triage tree

Run these steps in order when diagnosing a hang, freeze, or unresponsive daemon.
Bundles live strictly on the host where the incident happened and never sync
across machines.

1.  Run `emacs-hang-dump --status` and branch on live state:
    -   Live hang (`UNRESPONSIVE`): run `emacs-hang-dump --inspect latest` if a
        bundle for the current PID was captured within the last 15 minutes;
        otherwise capture passively with bare `emacs-hang-dump` and then run
        `emacs-hang-dump --inspect latest`
    -   Past hang (`RESPONSIVE` or `NOT RUNNING` with a recent bundle): check
        the `current` vs `older` PID column (`current` means Emacs recovered;
        `older` means Emacs restarted), then run `emacs-hang-dump --inspect
        latest` (or pass a specific bundle name or suffix)
    -   No matching bundle (`RESPONSIVE` or `NOT RUNNING` with no recent
        bundle): inspect the crash, restart, and watchdog logs listed under
        [Watchdog and crash-log controls](#watchdog-and-crash-log-controls)
        (reading macOS `.ips` reports in bounded slices before `Binary Images:`),
        and if Emacs is responsive inspect a bounded tail of `*Messages*` and
        `*Warnings*` with a 3s timeout (never `-a ""`) plus recent commits
        (`git -C ~/proj/dotfiles log -n 10 --oneline`)
2.  Interpret `summary.txt` and drill into raw files only on ambiguity:
    -   Clear demangled `.eln` function or Lisp frame: move straight to source
        correlation without loading raw `native-stack.txt`
    -   Bytecode or interpreted loop (`exec_byte_code` or `eval_sub` with no
        non-`server` `.eln` frames): if Emacs is still hung, report the native
        findings and ask before running `--lisp` or `--recover`; for a past
        hang, inspect bounded slices of the main-thread `Call graph:` before
        `Binary Images:` and check `open-files.txt` for GC, regex, file I/O, or
        pipes
    -   Linux `kernel.yama.ptrace_scope=1` (`EPERM`): use `/proc/<pid>/wchan`,
        `open-files.txt`, and `lisp-backtrace.txt` (when present), or allow
        native stacks with `sudo sysctl kernel.yama.ptrace_scope=0` or
        `sudo eu-stack -p <PID>`
3.  Correlate the culprit in `~/proj/dotfiles/config/doom/`,
    `~/.config/doom-local/` (when present), and
    `~/.config/emacs/.local/straight/repos/`. Verify fixes only against an
    isolated daemon (`emacs --daemon="doom-verify-$$"`), leaving the live daemon
    untouched until restart is approved.

### Safety guardrails

-   Get explicit confirmation before running `--lisp`, `--recover`
    (`emacs-unstuck`), `kill`, or restarting Emacs: `SIGUSR2` aborts timers,
    process filters, and byte-compiled loops, and `--recover` unwinds active
    work via `(top-level)`
-   Never run bare `emacsclient` without a timeout or with `-a ""` against the
    main server socket (it hangs on frozen daemons or spawns a second daemon on
    stale sockets)
-   Let `emacs-hang-dump` discover the main daemon via its server socket rather
    than targeting Emacs with ad-hoc `pgrep` or `pkill` (batch workers,
    native-comp children, and isolated test daemons spin CPU legitimately)
-   Read raw `native-stack.txt` and `.ips` crash files in bounded slices and
    stop before `Binary Images:`
-   Keep raw bundle excerpts, private file or buffer names, and host paths out
    of `~/proj/dotfiles`

### Bundle layout and privacy

Captures live outside repositories under
`${XDG_STATE_HOME:-~/.local/state}/emacs-hangs/YYYYMMDD-HHMMSS-<pid>-<reason>/`
with `0700` directory permissions, `0600` files, and automatic retention pruning
(newest 20 bundles, 50 MiB total cap).

| File | Contents |
| :--- | :--- |
| `summary.txt` | Pre-computed <= 55-line forensic digest: `Top culprit:` 1-liner, main-thread demangled `.eln` and non-boilerplate C/leaf frames (excluding `Binary Images:` and idle background threads), bytecode or `ptrace_scope` notes, optional Lisp excerpt, and notable open FDs |
| `meta.txt` | Timestamp, OS, trigger reason, hang class (`cpu-spin` vs `blocked-io`), CPU delta, PID, socket, and per-stage capture status |
| `native-stack.txt` | macOS `/usr/bin/sample` call graph (C and hex-mangled `F<hex>_...` `.eln` symbols) or Linux `eu-stack` / `gstack` / `gdb` plus `/proc/<pid>/stack` |
| `open-files.txt` | macOS `lsof -n -P -a -d ^txt -p <pid>` (excludes mapped libraries; keeps `cwd`, sockets, pipes, and regular FDs) or Linux `/proc/<pid>/{cmdline,wchan,stat,status,task,fd}` plus filtered `lsof` |
| `lisp-backtrace.txt` | Present only for `--lisp` and `--recover`: `mapbacktrace` frames, `timer-event-last{,-1,-2}`, active timers, processes, GC stats, buffer metadata (no contents), and bounded `*Messages*` tail |

-   Automated watchdog bundles always record
    `lisp_backtrace_status: skipped-passive` because the watchdog never sends
    `SIGUSR2`
-   `lisp-backtrace.txt` can still time out during manual `--lisp` or
    `--recover` when Emacs is blocked inside a C syscall or `inhibit-redisplay`;
    rely on `summary.txt`, `native-stack.txt`, and `open-files.txt` in that case

### Watchdog and crash-log controls

The passive watchdog checks every 60 seconds while the screen is unlocked,
confirming hangs across 3 `emacsclient` probes (~45 seconds total) with a
sleep-jump guard and a 15-minute per-PID cooldown. Healthy, idle, locked, and
cooldown ticks emit zero log output so logs hold only real captures and errors.

-   macOS LaunchAgent (`com.cashweaver.emacs-hang-watchdog`, rendered from
    `macos/LaunchAgents/com.cashweaver.emacs-hang-watchdog.plist.template` by
    `scripts/config/setup_env.sh`) and crash logs:

```bash
launchctl print "gui/$(id -u)/com.cashweaver.emacs-hang-watchdog"
tail -n 50 ~/Library/Logs/emacs-hang-watchdog.log
ls -lt ~/Library/Logs/DiagnosticReports/Emacs*.ips 2>/dev/null | head -n 5
launchctl bootout "gui/$(id -u)/com.cashweaver.emacs-hang-watchdog"
launchctl bootstrap "gui/$(id -u)" ~/Library/LaunchAgents/com.cashweaver.emacs-hang-watchdog.plist
```

-   Fedora and Linux `systemd --user` timer (`emacs-hang-watchdog.timer` and
    `emacs-hang-watchdog.service`) and crash logs:

```bash
systemctl --user enable --now emacs-hang-watchdog.timer
systemctl --user status emacs-hang-watchdog.timer --no-pager
journalctl --user -u emacs-hang-watchdog.service -n 50 --no-pager
journalctl --user -u emacs.service -n 40 --no-pager
coredumpctl list --no-pager -n 5 emacs
```
