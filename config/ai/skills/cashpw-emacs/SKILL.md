---
name: cashpw-emacs
description: >-
  Develops, tests, and debugs Doom Emacs configurations and Lisp libraries
  headlessly. Use when editing Doom Org configs, tangling Emacs Lisp files,
  running Doom setup or health checks, running ERT test suites, or debugging
  Emacs daemons and Org Agenda. Don't use for non-Emacs editors, system
  services, or unrelated dotfiles.
---

# Doom Emacs development and debugging

Pair-program with the user to develop, test, and debug Doom Emacs configurations
headlessly and autonomously.

> [!IMPORTANT] Ask the user for the specific error message, symptom, or target
> configuration before editing when they have not provided one.

## Authoritative repo hubs (read first)

Defer architecture details, traps, and overlay conventions to the canonical repo
guides:

-   Personal Doom invariants, tangling, and transclusion anchors:
    `~/proj/dotfiles/config/doom/AGENTS.md`.
-   Daemon, Org Agenda, and `use-package!` debugging:
    `~/proj/dotfiles/config/doom/docs/debugging.md`.
-   Blog publishing (`cashpw-blog`, `SPC m m b`):
    `~/proj/dotfiles/config/doom/docs/publishing.md`.
-   Local overlay (`~/.config/doom-local/`, when present):
    `~/.config/doom-local/AGENTS.md`.

Read installed package source locally rather than guessing APIs:

-   Doom framework: `~/.config/emacs`
-   Installed packages: `~/.config/emacs/.local/straight/repos/`
-   Personal config symlink: `~/.config/doom`
-   Optional local overlay: `~/.config/doom-local/`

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

```bash
# Personal libraries (all 6 lisp/*-test.el suites)
B="$(ls -d ~/.config/emacs/.local/straight/build-*/ | tail -n 1)" && emacs --batch -Q \
  -L ~/proj/dotfiles/config/doom/lisp \
  -L "${B}org" -L "${B}ox-hugo" -L "${B}tomelr" -L "${B}dash" -L "${B}s" -L "${B}f" \
  -L "${B}compat" -L "${B}citeproc" -L "${B}parsebib" -L "${B}queue" \
  -L "${B}string-inflection" -L "${B}request" \
  -L "${B}jsonrpc" -L "${B}eglot" -L "${B}refactor" -L "${B}flymake" \
  -l cashpw-agent-notes-test -l cashpw-blog-test -l cashpw-projectile-titles-test \
  -l cashpw-prose-test -l cashpw-time-test -l cashpw-weather-test \
  -f ert-run-tests-batch-and-exit
```

Use the commands in `~/.config/doom-local/AGENTS.md` (when present) for optional
local overlay test suites.

## Isolated daemon verification

Launch an isolated socket (`TERM=xterm-256color emacs --daemon="verify-$$"`),
inspect `*Messages*` and `*Warnings*` via `emacsclient --socket-name`, and run
`(kill-emacs)` on exit when startup errors, UI or agenda hooks, or overlay
interactions require a live Doom session without disturbing the user's daemon
(see `~/proj/dotfiles/config/doom/docs/debugging.md`).
