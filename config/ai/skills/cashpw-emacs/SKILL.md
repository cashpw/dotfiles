---
name: cashpw-emacs
description: Guidelines, workflows, and verification commands for autonomous, AI/LLM-driven development, testing, and debugging of Emacs and Doom configurations.
---

Pair-program with the user to develop, test, and debug Doom Emacs configurations
headlessly and autonomously.

> [!IMPORTANT] **Initial Step**: If the user has not provided a specific error
> message, symptom, or target configuration, ask them before editing.

## Authoritative Repo Hubs (Read First)

Defer architecture details, traps, and overlay conventions to the canonical repo
guides:

-   **Personal Doom invariants, tangling, and transclusion anchors**:
    `~/proj/dotfiles/config/doom/AGENTS.md`
-   **Daemon, Org Agenda, and `use-package!` debugging**:
    `~/proj/dotfiles/config/doom/docs/debugging.md`
-   **Blog publishing (`cashpw-blog`, `SPC m m b`)**:
    `~/proj/dotfiles/config/doom/docs/publishing.md`
-   **Local overlay (`~/.config/doom-local/`, when present)**:
    `~/.config/doom-local/AGENTS.md`

Local source paths: Doom framework at `~/.config/emacs`, installed packages
under `~/.config/emacs/.local/straight/repos/`, personal config symlinked at
`~/.config/doom`, optional local overlay at `~/.config/doom-local/`. Prefer
reading installed package source locally over guessing APIs.

## Core Editing and Tangling Workflow

Never hand-edit tangled `.el` files (`config.el`, `init.el`, `packages.el`,
`config-personal.el`, `init-personal.el`, `packages-personal.el`, `tests.el`,
`config-local.el`, `init-local.el`, `packages-local.el`, `tests-local.el`). Edit the
owning `.org` source file and tangle from the top level:

```bash
# Personal config (recursively expands #+INCLUDE: from config-personal.org)
emacs --batch -Q -l org -l ox --eval '(let ((f (expand-file-name "~/proj/dotfiles/config/doom/config-personal.org"))) (with-current-buffer (find-file-noselect f) (let ((s (buffer-string))) (with-temp-buffer (insert s) (setq buffer-file-name (concat f ".tmp") default-directory (file-name-directory f)) (org-mode) (org-export-expand-include-keyword) (set-buffer-modified-p nil) (org-babel-tangle)))))' && rm -f ~/proj/dotfiles/config/doom/config-personal.org.tmp

# Base loader (config.org -> init.el, config.el, packages.el)
emacs --batch -Q -l org --eval '(org-babel-tangle-file (expand-file-name "~/proj/dotfiles/config/doom/config.org"))'

# Optional local overlay (when ~/.config/doom-local/config-local.org exists)
emacs --batch -Q -l org --eval '(org-babel-tangle-file (expand-file-name "~/.config/doom-local/config-local.org"))'
```

## Headless Doom Sync and Diagnostics

Always pass `TERM=dumb`, `-!` (skip prompts), and `--pager cat` (avoid pagers):

```bash
TERM=dumb ~/.config/emacs/bin/doom -! --pager cat sync
TERM=dumb ~/.config/emacs/bin/doom -! --pager cat doctor
```

Avoid running plain `emacs --batch -f batch-byte-compile` on tangled Doom
configs (`config-personal.el` emits false positives on Doom macros like `map!`).
Reserve batch byte-compilation (`byte-compile-error-on-warn t`) for standalone
libraries under `lisp/*.el` and delete `.elc` outputs afterward.

## Testing Lisp Libraries (ERT)

```bash
# Personal libraries (cashpw-blog, cashpw-time, cashpw-weather)
B="$(ls -d ~/.config/emacs/.local/straight/build-*/ | tail -n 1)" && emacs --batch -Q \
  -L ~/proj/dotfiles/config/doom/lisp \
  -L "${B}org" -L "${B}ox-hugo" -L "${B}tomelr" -L "${B}dash" -L "${B}s" -L "${B}f" \
  -L "${B}compat" -L "${B}citeproc" -L "${B}parsebib" -L "${B}queue" \
  -L "${B}string-inflection" -L "${B}request" \
  -l cashpw-blog-test -l cashpw-time-test -l cashpw-weather-test \
  -f ert-run-tests-batch-and-exit
```

For optional local overlay test suites, use the commands in
`~/.config/doom-local/AGENTS.md` (when present).

## Isolated Daemon Verification

When startup errors, UI/agenda hooks, or overlay interactions require a live
Doom session without disturbing the user's daemon, launch an isolated socket
(`TERM=xterm-256color emacs --daemon="verify-$$"`), inspect
`*Messages*`/`*Warnings*` via `emacsclient --socket-name`, and always run
`(kill-emacs)` on exit (see `~/proj/dotfiles/config/doom/docs/debugging.md`).
