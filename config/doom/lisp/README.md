# Personal Doom Emacs Lisp libraries

Standalone, tested Emacs Lisp libraries added to the load path by the base Doom
configuration.

## Libraries and test suites

| Library | Test suite | Purpose |
| :--- | :--- | :--- |
| [cashpw-agent-notes.el](cashpw-agent-notes.el) | [cashpw-agent-notes-test.el](cashpw-agent-notes-test.el) | List-safe `# @agent:` comment insertion, block-aware marker scanner/jumper, `gptel-rewrite` prose style hook, and comment-only marker font-lock. |
| [cashpw-blog.el](cashpw-blog.el) | [cashpw-blog-test.el](cashpw-blog-test.el) | Direct Org note scanner, derived `'cashpw-hugo` backend, fail-closed staging verifier, interactive `SPC m m b` commands, and batch CLI exporter for `cashpw.com`. |
| [cashpw-display-guards.el](cashpw-display-guards.el) | [cashpw-display-guards-test.el](cashpw-display-guards-test.el) | Defensive `popon`, `emojify`, and `flymake-popon` overrides guarding terminal/daemon `(window-end)` hangs, `jit-lock` `sit-for` re-entrancy, and diagnostic wrapping. |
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

Run all six Emacs Regression Testing (ERT) suites headlessly in batch mode:

```bash
B="$(ls -d ~/.config/emacs/.local/straight/build-*/ | tail -n 1)" && emacs --batch -Q \
  -L ~/proj/dotfiles/config/doom/lisp \
  -L "${B}org" -L "${B}ox-hugo" -L "${B}tomelr" -L "${B}dash" -L "${B}s" -L "${B}f" \
  -L "${B}compat" -L "${B}citeproc" -L "${B}parsebib" -L "${B}queue" \
  -L "${B}string-inflection" -L "${B}request" \
  -L "${B}jsonrpc" -L "${B}eglot" -L "${B}refactor" -L "${B}flymake" \
  -l cashpw-agent-notes-test -l cashpw-blog-test -l cashpw-display-guards-test -l cashpw-projectile-titles-test \
  -l cashpw-prose-test -l cashpw-time-test -l cashpw-weather-test \
  -f ert-run-tests-batch-and-exit
```
