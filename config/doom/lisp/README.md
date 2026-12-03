# Personal Doom Emacs Lisp Libraries

Standalone, tested Emacs Lisp libraries added to `load-path` by `config/doom/config.el`.

## Libraries and Test Suites

| Library | Test Suite | Purpose |
| :--- | :--- | :--- |
| [cashpw-agent-notes.el](cashpw-agent-notes.el) | [cashpw-agent-notes-test.el](cashpw-agent-notes-test.el) | List-safe `# @agent:` comment insertion, `[agent-added]` fence unwrapping, block-aware marker scanner/jumper, `gptel-rewrite` prose style hook, and comment-only marker font-lock. |
| [cashpw-blog.el](cashpw-blog.el) | [cashpw-blog-test.el](cashpw-blog-test.el) | Direct Org note scanner, derived `'cashpw-hugo` backend, fail-closed staging verifier, interactive `SPC m m b` commands, and batch CLI exporter for `cashpw.com`. |
| [cashpw-time.el](cashpw-time.el) | [cashpw-time-test.el](cashpw-time-test.el) | Date and time constants, ISO week conversions, weekday scheduling helpers, and temporal predicates. |
| [cashpw-weather.el](cashpw-weather.el) | [cashpw-weather-test.el](cashpw-weather-test.el) | Weather forecast client and temperature-threshold crossing helpers for home automation tasks. |

## Running ERT Tests

Run all four test suites headlessly in batch mode:

```bash
B="$(ls -d ~/.config/emacs/.local/straight/build-*/ | tail -n 1)" && emacs --batch -Q \
  -L ~/proj/dotfiles/config/doom/lisp \
  -L "${B}org" -L "${B}ox-hugo" -L "${B}tomelr" -L "${B}dash" -L "${B}s" -L "${B}f" \
  -L "${B}compat" -L "${B}citeproc" -L "${B}parsebib" -L "${B}queue" \
  -L "${B}string-inflection" -L "${B}request" \
  -l cashpw-agent-notes-test -l cashpw-blog-test -l cashpw-time-test -l cashpw-weather-test \
  -f ert-run-tests-batch-and-exit
```
