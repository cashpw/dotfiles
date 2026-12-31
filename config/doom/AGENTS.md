# Personal Doom Emacs Agent Guidelines

Literate personal Doom Emacs config (`~/proj/dotfiles/config/doom`, symlinked to `~/.config/doom`). Framework: `~/.config/emacs`; packages: `~/.config/emacs/.local/straight/repos/`. Read local package source before guessing APIs.

## Runtime environment

-   **Persistent daemon with borderless GUI default on macOS**: Runs `emacs --daemon` serving borderless GUI frames (`(undecorated . t)`, `(frame-resize-pixelwise t)`) launched via `mod+d` (`macos/bin/rofi-popup.sh` -> `emacsclient -c -n`) under AeroSpace and closed via `macos/bin/aerospace-close.py`.
-   **Terminal frames for CLI and remote sessions**: Also attaches terminal frames (`emacsclient -t`, e.g. `e` alias and SSH/Cloudtop workflows). Keep custom UI, hooks, and previews working cleanly in both GUI and TTY frames.

## Editing, tangling, and syncing

-   **Never hand-edit tangled `.el` files** (`config.el`, `init.el`, `packages.el`, `config-personal.el`, `init-personal.el`, `packages-personal.el`, `tests.el`). Edit the owning `.org` file.
-   **Always tangle `config-personal.org` from top level** (expands `#+INCLUDE:` across `config-personal-*.org`; tangling a sub-file produces broken output):

```bash
emacs --batch -Q -l org -l ox --eval '(let ((f (expand-file-name "~/proj/dotfiles/config/doom/config-personal.org"))) (with-current-buffer (find-file-noselect f) (let ((s (buffer-string))) (with-temp-buffer (insert s) (setq buffer-file-name (concat f ".tmp") default-directory (file-name-directory f)) (org-mode) (org-export-expand-include-keyword) (set-buffer-modified-p nil) (org-babel-tangle)))))' && rm -f ~/proj/dotfiles/config/doom/config-personal.org.tmp
```

-   **Tangle `config.org` directly** (no includes; regenerates `init.el`, `config.el`, `packages.el`) and sync headlessly:

```bash
emacs --batch -Q -l org --eval '(org-babel-tangle-file (expand-file-name "~/proj/dotfiles/config/doom/config.org"))'
TERM=dumb ~/.config/emacs/bin/doom -! --pager cat sync
TERM=dumb ~/.config/emacs/bin/doom -! --pager cat doctor
```

## Testing Lisp libraries (`lisp/*-test.el`) and tangled config (`tests.el`)

```bash
(
  B="$(ls -d ~/.config/emacs/.local/straight/build-*/ | tail -n 1)"
  set --
  for f in ~/proj/dotfiles/config/doom/lisp/*-test.el; do
    [ -e "$f" ] || continue
    set -- "$@" -l "$(basename "$f" .el)"
  done
  emacs --batch -Q \
    -L ~/proj/dotfiles/config/doom/lisp \
    -L "${B}org" -L "${B}org-fc" -L "${B}persist" -L "${B}hydra" \
    -L "${B}ox-hugo" -L "${B}tomelr" -L "${B}dash" -L "${B}s" -L "${B}f" \
    -L "${B}compat" -L "${B}citeproc" -L "${B}parsebib" -L "${B}queue" \
    -L "${B}string-inflection" -L "${B}request" \
    -L "${B}jsonrpc" -L "${B}eglot" -L "${B}refactor" -L "${B}flymake" \
    -L "${B}visual-fill-column" \
    "$@" -f ert-run-tests-batch-and-exit
)
```

To run the tangled `tests.el` suite against an isolated headless daemon:

```bash
SOCK="doom-test-$$"
trap 'emacsclient --socket-name "$SOCK" --eval "(let ((kill-emacs-hook nil)) (kill-emacs))" >/dev/null 2>&1 || true' EXIT
TERM=xterm-256color DOOM_LOCAL_DIR=/nonexistent emacs --daemon="$SOCK" >/dev/null 2>&1
emacsclient --socket-name "$SOCK" --eval '(progn (load (expand-file-name "~/proj/dotfiles/config/doom/tests.el")) (let ((stats (ert-run-tests-batch t))) (list :total (ert-stats-total stats) :passed (ert-stats-completed-expected stats) :failed (ert-stats-completed-unexpected stats))))'
```

## Organization and lazy-loading

-   **Selective 2-tier literate structure**: Group related configuration in conceptual `config-personal-*.org` modules included from `config-personal.org`. Split out a dedicated per-package `.org` file only when a package exceeds ~250-300 lines or owns a standalone workflow (for example `gptel`, `org-super-agenda`, `notmuch`, `elfeed`); avoid creating dozens of tiny per-package files.
-   **Extract cohesive Elisp into `lisp/`**: Prefer encapsulating custom logic into dedicated standalone `lisp/cashpw-*.el` libraries with matching `lisp/cashpw-*-test.el` ERT suites (small single-purpose libraries like `cashpw-isbn.el` and `cashpw-biblio.el` are encouraged alongside larger modules like `cashpw-blog.el`), keeping `.org` files thin and declarative. Keep external `require`s lazy and inject personal secrets or paths via `defcustom` so `-Q` ERT suites stay fast without extra `-L` flags; wire interactive entrypoints with `:commands` and non-interactive helpers with `:autoload`.
-   **Keep `README.md` and `lisp/README.md` in sync**: Whenever adding, renaming, or splitting a module or `lisp/` file, update the overviews in [README.md](README.md) and [lisp/README.md](lisp/README.md).
-   **Defer `use-package!` blocks where natural**: `use-package-always-defer` is `nil` here, so add `:after`, `:commands`, `:hook`, `:mode`, or `:defer t` on standalone non-core packages. Prioritize config fluency, legibility, and runtime performance over aggressive startup-time micro-optimizations (Emacs runs as a daemon), and keep interactive `SPC` entrypoints at top level with explicit `require` inside the command.

## Optional local overlay

`config.org` loads optional `~/.config/doom-local/` (`$DOOM_LOCAL_DIR`: `init-local.el`, `packages-local.el`, `config-local.el`, `lisp/`) and supports `cashpw/machine-predicates`. Keep this directory free of machine-private paths or overrides.

## Cross-repo transclusion anchor trap

**Trap**: Public note (`proj--blog.org`) transcludes 4 `:ID:` anchors in `config-personal-org-links.org` (Sidenotes, Epigraphs) and `config-personal-org-export.org` (Backlinks, Citations). Never remove or alter them; verify all 4 matches exist after Org edits:

```bash
rg -n --glob '*.org' ':ID:[ \t]+(17012046-9e32-465e-aecc-6221d41a4c9b|8ddef015-b20c-4555-a310-52f833677bc2|a888bc99-bf31-4827-80cd-577e1c669853|1488894d-b724-4539-a6d1-d6153b7eb343)' ~/proj/dotfiles/config/doom
```

## Topic spokes

-   When authoring, exporting, previewing, or publishing `cashpw.com`, read [docs/publishing.md](docs/publishing.md).
-   When debugging startups, isolated daemons, Org Agenda `org-element-at-point`, `use-package!` deferral, or Emacs hangs, freezes, and recovery, read [docs/debugging.md](docs/debugging.md).
