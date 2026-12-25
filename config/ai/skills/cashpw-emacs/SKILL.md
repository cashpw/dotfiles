---
name: cashpw-emacs
description: >-
  Diagnoses Emacs hangs, daemon failures, and Org Agenda bugs, and develops or
  tests Doom Emacs configs and Lisp libraries headlessly. Use when Emacs hangs,
  freezes, spins at high CPU, or stops responding to emacsclient, when
  investigating past Emacs incidents, or when editing Doom Org configs,
  tangling Elisp, or running Doom checks and ERT suites. Don't use for
  non-Emacs editors, unrelated system services (use cashpw-systemd), or other
  dotfiles.
---

# Doom Emacs development and debugging

Diagnose Emacs hangs, daemon failures, and Doom errors autonomously, and develop
or test Doom Emacs configs and Lisp libraries headlessly. Check local
diagnostics before asking questions on hangs or freezes; ask for the error
message, symptom, or target file before editing configs when the target is
unclear.

## Authoritative repo hubs (read first)

Defer architecture details, traps, and overlay conventions to the canonical repo
guides:

-   Personal Doom invariants, tangling, and transclusion anchors:
    `~/proj/dotfiles/config/doom/AGENTS.md`
-   Hang triage, daemon debugging, Org Agenda, and `use-package!`:
    `~/proj/dotfiles/config/doom/docs/debugging.md`
-   Blog publishing (`cashpw-blog`, `SPC m m b`):
    `~/proj/dotfiles/config/doom/docs/publishing.md`
-   Local overlay (`~/.config/doom-local/`, when present):
    `~/.config/doom-local/AGENTS.md`

Read installed package source locally rather than guessing APIs:

-   Doom framework: `~/.config/emacs`
-   Installed packages: `~/.config/emacs/.local/straight/repos/`
-   Personal config symlink: `~/.config/doom`
-   Optional local overlay: `~/.config/doom-local/`

## Diagnosing Emacs hangs and freezes

Hang bundles stay strictly on the host where the hang happened and never sync
across machines.

-   Start read-only with `emacs-hang-dump --status` and
    `emacs-hang-dump --inspect latest`
-   Run bare passive `emacs-hang-dump` only for a confirmed live hang with no
    recent bundle for the current PID
-   Get explicit user confirmation before running `emacs-hang-dump --lisp`,
    `emacs-hang-dump --recover` (`emacs-unstuck`), `kill`, or restarting Emacs:
    `SIGUSR2` aborts timers and process filters, and `--recover` unwinds active
    work via `(top-level)`
-   Never run bare `emacsclient` without a timeout or with `-a ""` against the
    main server socket
-   Read `~/proj/dotfiles/config/doom/docs/debugging.md` for the full triage
    tree, bundle layout, and watchdog or crash logs

## Core editing and tangling workflow

Edit the owning `.org` source file and tangle from the top level; never
hand-edit tangled `.el` files (`config.el`, `init.el`, `packages.el`,
`config-personal.el`, `init-personal.el`, `packages-personal.el`, `tests.el`,
`config-local.el`, `init-local.el`, `packages-local.el`, `tests-local.el`):

```bash
# Personal config (recursively expands #+INCLUDE: from config-personal.org)
emacs --batch -Q -l org -l ox --eval '(let ((f (expand-file-name "~/proj/dotfiles/config/doom/config-personal.org"))) (with-current-buffer (find-file-noselect f) (let ((s (buffer-string))) (with-temp-buffer (insert s) (setq buffer-file-name (concat f ".tmp") default-directory (file-name-directory f)) (org-mode) (org-export-expand-include-keyword) (set-buffer-modified-p nil) (org-babel-tangle)))))' && rm -f ~/proj/dotfiles/config/doom/config-personal.org.tmp

# Base loader (config.org -> init.el, config.el, packages.el)
emacs --batch -Q -l org --eval '(org-babel-tangle-file (expand-file-name "~/proj/dotfiles/config/doom/config.org"))'

# Optional local overlay (when ~/.config/doom-local/config-local.org exists)
emacs --batch -Q -l org --eval '(org-babel-tangle-file (expand-file-name "~/.config/doom-local/config-local.org"))'
```

## Headless Doom sync and diagnostics

Pass `TERM=dumb`, `-!` (skip prompts), and `--pager cat` (avoid pagers):

```bash
TERM=dumb ~/.config/emacs/bin/doom -! --pager cat sync
TERM=dumb ~/.config/emacs/bin/doom -! --pager cat doctor
```

Reserve batch byte-compilation (`byte-compile-error-on-warn t`) for standalone
libraries under `lisp/*.el` and delete `.elc` outputs afterward. Skip plain
`emacs --batch -f batch-byte-compile` on tangled Doom configs, because
`config-personal.el` emits false positives on Doom macros like `map!`.

## Testing Lisp libraries (ERT)

Run `~/proj/dotfiles/scripts/check.sh` to auto-discover and run all personal
`lisp/*-test.el` suites (or copy the standalone ERT and isolated-daemon commands
from `~/proj/dotfiles/config/doom/AGENTS.md`).

Use the commands in `~/.config/doom-local/AGENTS.md` (when present) for optional
local overlay test suites.

## Isolated daemon verification

Launch an isolated socket (`TERM=xterm-256color emacs --daemon="verify-$$"`),
inspect `*Messages*` and `*Warnings*` via `emacsclient --socket-name`, and run
`(kill-emacs)` on exit when startup errors, UI or agenda hooks, or overlay
interactions require a live Doom session without disturbing the user's daemon
(see `~/proj/dotfiles/config/doom/docs/debugging.md`).
