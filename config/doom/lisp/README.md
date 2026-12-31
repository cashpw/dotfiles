# Personal Doom Emacs Lisp libraries

Standalone, tested Emacs Lisp libraries added to the load path by the base Doom
configuration.

## Libraries and test suites

| Library | Test suite | Purpose |
| :--- | :--- | :--- |
| [cashpw-agent-notes.el](cashpw-agent-notes.el) | [cashpw-agent-notes-test.el](cashpw-agent-notes-test.el) | List-safe `# @agent:` comment insertion, block-aware marker scanner/jumper, `gptel-rewrite` prose style hook, and comment-only marker font-lock. |
| [cashpw-biblio.el](cashpw-biblio.el) | [cashpw-biblio-test.el](cashpw-biblio-test.el) | BibTeX author formatting, autokey generation, missing-field prompting, entry cleanup, Zotra YouTube/EWW helpers, and Google Books citation import. |
| [cashpw-blog.el](cashpw-blog.el) | [cashpw-blog-test.el](cashpw-blog-test.el) | Direct Org note scanner, derived `'cashpw-hugo` backend, fail-closed staging verifier, interactive `SPC m m b` commands, and batch CLI exporter for `cashpw.com`. |
| [cashpw-browser.el](cashpw-browser.el) | [cashpw-browser-test.el](cashpw-browser-test.el) | Unified `SPC o b` browser/search launcher, EWW visited-URL recording, per-engine query completion, and atomic `0600` `.eld` MRU history persistence. |
| [cashpw-display-guards.el](cashpw-display-guards.el) | [cashpw-display-guards-test.el](cashpw-display-guards-test.el) | Defensive `popon`, `emojify`, and `flymake-popon` overrides guarding terminal/daemon `(window-end)` hangs, `jit-lock` `sit-for` re-entrancy, and diagnostic wrapping. |
| [cashpw-fc.el](cashpw-fc.el) + [cashpw-fc-index.py](cashpw-fc-index.py) | [cashpw-fc-test.el](cashpw-fc-test.el) | Incremental Python 3.10+ `org-fc` indexer, pure-Elisp TSV stats/history readers, FSRS-6 comeback filter pipeline, step-aware intra-day queue with learn-ahead, leech classification, and review hygiene guards. |
| [cashpw-fc-ui.el](cashpw-fc-ui.el) | [cashpw-fc-ui-test.el](cashpw-fc-ui-test.el) | Emacs-native centered Zen `org-fc` review UI (`cashpw-fc-ui-mode` + `cashpw-fc-ui-review-mode`) with `visual-fill-column-mode`, blended header and mode lines, quiet single-shot recall expiry timer, semantic faces, and `*** Back` hairline dividers. |
| [cashpw-hang-debug.el](cashpw-hang-debug.el) | [cashpw-hang-debug-test.el](cashpw-hang-debug-test.el) | Sentinel-gated `:around` `debug` advice (`SIGUSR2`) writing atomic `0600` hook-free `mapbacktrace` diagnostics for manual `emacs-hang-dump --lisp` and `--recover` without disrupting interactive debugging. |
| [cashpw-isbn.el](cashpw-isbn.el) | [cashpw-isbn-test.el](cashpw-isbn-test.el) | Zero-dependency ISO 2108 ISBN-10 and ISBN-13 validation, canonical normalization, single-pass buffer extraction, and order-preserving completion selection. |
| [cashpw-org-todo-meta.el](cashpw-org-todo-meta.el) | [cashpw-org-todo-meta-test.el](cashpw-org-todo-meta-test.el) | Built-in `transient` TODO metadata checklist (`SPC m M` and post-capture) for editing Priority, Effort, Category, Schedule, and Deadline with dirty-only apply and `C-g`/suspend-safe marker cleanup. |
| [cashpw-projectile-titles.el](cashpw-projectile-titles.el) | [cashpw-projectile-titles-test.el](cashpw-projectile-titles-test.el) | Generic Projectile project title cache, static overrides, Marginalia `'projectile-project` annotator, and explicit-refresh hook. |
| [cashpw-prose.el](cashpw-prose.el) | [cashpw-prose-test.el](cashpw-prose-test.el) | Dual-backend prose linting pairing `harper-ls` (Eglot) with async `lint_prose` (Flymake), reversible buffer-local `flyspell-mode` handoff, Evil `z=`/`zg`/`]s`/`[s` keybindings, and untracked `~/.config/harper-ls/dictionary.txt`. |
| [cashpw-time.el](cashpw-time.el) | [cashpw-time-test.el](cashpw-time-test.el) | Date and time constants, ISO week conversions, weekday scheduling helpers, and temporal predicates. |
| [cashpw-weather.el](cashpw-weather.el) | [cashpw-weather-test.el](cashpw-weather-test.el) | Weather forecast client and temperature-threshold crossing helpers for home automation tasks. |

## Prose linting details

The prose linting library pairs Harper over Eglot for offline grammar and
spelling with an asynchronous Flymake backend running the composable prose
linter over standard input. When Harper attaches to a file-backed prose buffer,
it suspends Flyspell locally (restoring it on detach), keeps the Flymake
backend active after Eglot's attach reset, filters false-positive Harper hits on
Org syntax, list and table sentence counts, and code identifiers, and binds
familiar Evil spell keys while keeping Harper's user dictionary local and
untracked.

| Binding or path | Role |
| :--- | :--- |
| `z=` | Trigger interactive Harper code actions (`refactor`) at point. |
| `zg` / `C-u zg` / `C-u C-u zg` | Add the word at point to Harper's user, workspace, or file dictionary. |
| `]s` / `[s` | Jump to the next or previous Flymake diagnostic. |
| `~/.config/harper-ls/dictionary.txt` | Local untracked Harper personal dictionary (never stored in dotfiles). |

## Running batch test suites

Run all Emacs Regression Testing (ERT) suites headlessly in batch mode:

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
