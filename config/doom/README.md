# Personal Doom Emacs configuration

Literate personal Doom Emacs configuration symlinked into the Doom config
directory from dotfiles. Settings and package declarations live in modular Org
files assembled via include directives into the top-level personal config and
tangled to Emacs Lisp. See [AGENTS.md](AGENTS.md) for tangling, syncing, and
testing commands.

## Entry points and directories

| Path | Role |
| :--- | :--- |
| [config.org](config.org) | Base loader tangling `init.el`, `config.el`, and `packages.el`, plus optional `~/.config/doom-local/` overlay loading. |
| [config-personal.org](config-personal.org) | Top-level personal literate config (`~/.config/doom` -> `~/proj/dotfiles/config/doom`) including all `config-personal-*.org` modules and tangling `config-personal.el`, `init-personal.el`, `packages-personal.el`, and `tests.el`. |
| [lisp/README.md](lisp/README.md) | Custom standalone Elisp libraries (`cashpw-agent-notes.el`, `cashpw-biblio.el`, `cashpw-blog.el`, `cashpw-browser.el`, `cashpw-display-guards.el`, `cashpw-fc.el`, `cashpw-fc-ui.el`, `cashpw-hang-debug.el`, `cashpw-isbn.el`, `cashpw-org-todo-meta.el`, `cashpw-projectile-titles.el`, `cashpw-prose.el`, `cashpw-time.el`, `cashpw-weather.el`) and Emacs Regression Testing (ERT) suites. |
| [docs/publishing.md](docs/publishing.md) | End-to-end `cashpw.com` blog authoring, export, preview, and deploy runbook. |
| [docs/debugging.md](docs/debugging.md) | Headless daemon verification, Org Agenda buffer safety, `use-package!` troubleshooting, and Emacs hang capture and recovery. |
| [AGENTS.md](AGENTS.md) | Agent invariants, tangle/sync/test commands, and cross-repo transclusion anchor guard. |

## Live prose linting

Live prose checking is implemented in [lisp/cashpw-prose.el](lisp/cashpw-prose.el)
and covered by [lisp/cashpw-prose-test.el](lisp/cashpw-prose-test.el). It pairs
two complementary backends across Org, Markdown, plain text, commit buffers,
email compose buffers, and Emacs Everywhere popups:

- Harper over Eglot provides offline English grammar and spelling diagnostics
  for file-backed prose buffers, temporarily disabling buffer-local Flyspell on
  attach and restoring it cleanly on detach so global Flyspell stays available
  for code comments and fileless email drafts
- The custom prose linter runs asynchronously over standard input as a native
  Flymake backend, enforcing Org-aware masking, structural rules, safety rules,
  and isolated personal Vale styles alongside Harper without competing for
  Eglot's single language-server slot

The Harper personal dictionary and `lint_prose` personal glossary stay local and
untracked outside dotfiles so machine-local vocabulary never leaks into the
public repository.

| Binding or path | Role |
| :--- | :--- |
| `z=` | Open interactive Harper code actions (`refactor`) at point in normal state. |
| `zg` / `C-u zg` / `C-u C-u zg` | Add the flagged word at point to Harper's user, workspace, or file dictionary (plain `zg` falls back to the `lint_prose` glossary when Harper has no action and `lint_prose` flagged an unexpanded acronym). |
| `zG` / `C-u zG` | Add the term or acronym at point (or active visual selection; `C-u` prompts to edit) to `lint_prose`'s personal glossary and refresh Flymake. |
| `]s` / `[s` | Jump to the next or previous Flymake prose diagnostic in motion state. |
| `~/.config/harper-ls/dictionary.txt` | Local untracked Harper user dictionary (intentionally absent from dotfiles). |
| `~/.config/lint_prose/glossary.txt` | Local untracked `lint_prose` glossary (override via `LINT_PROSE_GLOSSARY_PATH` or `cashpw-prose-glossary-file`). |
| `scripts/config/install_harper.sh` | Pinned SHA-256 installer placing `harper-ls` and `harper-cli` in `~/.local/bin/`. |
| `scripts/config/install_vale.sh` | Pinned SHA-256 installer placing `vale` in `~/.local/bin/vale`. |

## Planning workflow

Daily and weekly planning lives in [config-personal-org-agenda.org](config-personal-org-agenda.org)
using ISO week tags (`YYYYwWW`, computed in [lisp/cashpw-time.el](lisp/cashpw-time.el))
and a pinned `header-line-format` capacity indicator provided by
`summarize-agenda-time-mode` (zero-I/O scan of `effort-minutes` at line start,
highlighting overscheduled views in bold error face):

-   **Capacity limits**: `6:00` daily (summing open planning entries on today's
    agenda) and `30:00` weekly (summing open entries tagged locally with the
    current ISO week).
-   **Day view (`.today`)**: Opened with `SPC d d` or `SPC d p d`. Shows today's
    schedule alongside `This Week's Priorities (YYYYwWW)` with the daily
    capacity indicator pinned in the header line.
-   **Week planner (`.plan-week`)**: Opened with `SPC d p w`. Non-daily backlog
    board grouping open tasks into `This Week`, `Next Week`, `Future Weeks`, and
    `Backlog` (excluding `:unscheduled:`, `:everyday:`, `PROJ`, and already
    scheduled or deadlined items) with the weekly capacity indicator pinned in
    the header line.

Backlog triage bindings in Org Agenda (`evil-org-agenda-mode-map`):

| Binding | Role |
| :--- | :--- |
| `w .` | Assign the entry at point to the current ISO week (`cashpw/org-agenda-assign-to-this-week`). |
| `w n` | Assign the entry at point to next ISO week (`cashpw/org-agenda-assign-to-next-week`). |
| `w w` | Prompt for a custom `YYYYwWW` week tag, or empty input to clear it (`cashpw/org-agenda-assign-to-week`). |
| `B f W` | Bulk assign marked entries via `org-agenda-bulk-custom-functions` (`?W`), prompting for `.` (this week), `n` (next week), or `w` (custom week). |

## Modular personal Org files

### Core and languages

-   [config-personal-doom.org](config-personal-doom.org): Core Doom Emacs UI, keybindings, and editor settings.
-   [config-personal-ai.org](config-personal-ai.org): LLM and AI integrations.
-   [config-personal-elisp.org](config-personal-elisp.org): Emacs Lisp editing helpers.
-   [config-personal-pdf.org](config-personal-pdf.org): PDF viewing and annotation.
-   [config-personal-protobuf.org](config-personal-protobuf.org): Protocol Buffers editing settings.
-   [config-personal-toml.org](config-personal-toml.org): TOML editing settings.

### Org-mode modules

-   [config-personal-org.org](config-personal-org.org): Core Org-mode configuration, blog export keybindings, and Org sub-module includes.
-   [config-personal-org-agenda.org](config-personal-org-agenda.org): Org Agenda files, views, capacity indicators, and schedules.
-   [config-personal-org-capture.org](config-personal-org-capture.org): Org capture templates.
-   [config-personal-org-export.org](config-personal-org-export.org): Org export, Hugo blog export wiring, and citation setup.
-   [config-personal-org-flashcards.org](config-personal-org-flashcards.org): Spaced repetition flashcard configuration.
-   [config-personal-org-links.org](config-personal-org-links.org): Custom link types, smart-quote helpers, and literate blog documentation blocks.
-   [config-personal-org-roam.org](config-personal-org-roam.org): Zettelkasten note workflows.
-   [config-personal-org-todo.org](config-personal-org-todo.org): TODO state transitions, logging, and archiving hooks.

### Applications

-   [config-personal-app-asana.org](config-personal-app-asana.org): Asana integration.
-   [config-personal-app-browser.org](config-personal-app-browser.org): Web browser integration.
-   [config-personal-app-calc.org](config-personal-app-calc.org): Emacs Calculator settings.
-   [config-personal-app-calendar.org](config-personal-app-calendar.org): Emacs Calendar location settings.
-   [config-personal-app-dictionary.org](config-personal-app-dictionary.org): Dictionary lookup tools.
-   [config-personal-app-e-reader.org](config-personal-app-e-reader.org): Electronic book reading.
-   [config-personal-app-ediff.org](config-personal-app-ediff.org): Ediff interactive diff settings.
-   [config-personal-app-emacs-everywhere.org](config-personal-app-emacs-everywhere.org): Emacs Everywhere system text-field editing.
-   [config-personal-app-email.org](config-personal-app-email.org): Email client configuration (Notmuch).
-   [config-personal-app-gnuplot.org](config-personal-app-gnuplot.org): Gnuplot integration.
-   [config-personal-app-image-viewer.org](config-personal-app-image-viewer.org): Image viewing settings.
-   [config-personal-app-jujutsu.org](config-personal-app-jujutsu.org): Jujutsu version control integration.
-   [config-personal-app-pandoc.org](config-personal-app-pandoc.org): Pandoc integration.
-   [config-personal-app-rss.org](config-personal-app-rss.org): Feed reader configuration (Elfeed).
-   [config-personal-app-typing.org](config-personal-app-typing.org): Typing practice tools.
-   [config-personal-app-vc.org](config-personal-app-vc.org): Built-in version control settings.
