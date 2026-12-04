# Personal Doom Emacs Configuration

Literate personal Doom Emacs configuration symlinked from `~/.config/doom` to `~/proj/dotfiles/config/doom`. Settings and package declarations live in modular `.org` files assembled via `#+INCLUDE:` into `config-personal.org` and tangled to Emacs Lisp. See [AGENTS.md](AGENTS.md) for tangling, syncing, and testing commands.

## Entry Points and Directories

| Path | Role |
| :--- | :--- |
| [config.org](config.org) | Base loader tangling `init.el`, `config.el`, and `packages.el`, plus optional `~/.config/doom-local/` overlay loading. |
| [config-personal.org](config-personal.org) | Top-level personal literate config including all `config-personal-*.org` modules and tangling `config-personal.el`, `init-personal.el`, `packages-personal.el`, and `tests.el`. |
| [lisp/README.md](lisp/README.md) | Custom standalone Elisp libraries (`cashpw-agent-notes.el`, `cashpw-blog.el`, `cashpw-time.el`, `cashpw-weather.el`) and ERT test suites. |
| [docs/publishing.md](docs/publishing.md) | End-to-end `cashpw.com` blog authoring, export, preview, and deploy runbook. |
| [docs/debugging.md](docs/debugging.md) | Headless daemon verification, Org Agenda buffer safety, and `use-package!` troubleshooting. |
| [AGENTS.md](AGENTS.md) | Agent invariants, tangle/sync/test commands, and cross-repo transclusion anchor guard. |

## Modular Personal Org Files

### Core and Languages

-   [config-personal-doom.org](config-personal-doom.org): Core Doom Emacs UI, keybindings, and editor settings.
-   [config-personal-ai.org](config-personal-ai.org): LLM and AI integrations.
-   [config-personal-elisp.org](config-personal-elisp.org): Emacs Lisp editing helpers.
-   [config-personal-pdf.org](config-personal-pdf.org): PDF viewing and annotation.
-   [config-personal-protobuf.org](config-personal-protobuf.org): Protocol Buffers editing settings.
-   [config-personal-toml.org](config-personal-toml.org): TOML editing settings.

### Org-mode Modules

-   [config-personal-org.org](config-personal-org.org): Core Org-mode configuration, `SPC m m b` blog keybindings, and Org sub-module includes.
-   [config-personal-org-agenda.org](config-personal-org-agenda.org): Org Agenda files, views, capacity headers, and schedules.
-   [config-personal-org-capture.org](config-personal-org-capture.org): Org capture templates.
-   [config-personal-org-export.org](config-personal-org-export.org): Org export, `ox-hugo` / `cashpw-blog` wiring, and citation setup.
-   [config-personal-org-flashcards.org](config-personal-org-flashcards.org): `org-fc` spaced repetition configuration.
-   [config-personal-org-links.org](config-personal-org-links.org): Custom link types, smart-quote helpers, and literate blog documentation blocks.
-   [config-personal-org-roam.org](config-personal-org-roam.org): Zettelkasten (`org-roam` / `org-mem`) workflows.
-   [config-personal-org-todo.org](config-personal-org-todo.org): TODO state transitions, logging, and archiving hooks.

### Applications

-   [config-personal-app-asana.org](config-personal-app-asana.org): Asana integration.
-   [config-personal-app-browser.org](config-personal-app-browser.org): Web browser integration.
-   [config-personal-app-calc.org](config-personal-app-calc.org): Emacs Calculator (`calc`).
-   [config-personal-app-calendar.org](config-personal-app-calendar.org): Calendar integration.
-   [config-personal-app-dictionary.org](config-personal-app-dictionary.org): Dictionary lookup tools.
-   [config-personal-app-e-reader.org](config-personal-app-e-reader.org): EPUB and e-book reading.
-   [config-personal-app-ediff.org](config-personal-app-ediff.org): Ediff interactive diff settings.
-   [config-personal-app-emacs-everywhere.org](config-personal-app-emacs-everywhere.org): `emacs-everywhere` system text-field editing.
-   [config-personal-app-email.org](config-personal-app-email.org): Email client configuration (Notmuch).
-   [config-personal-app-games.org](config-personal-app-games.org): Games and recreational tools.
-   [config-personal-app-gnuplot.org](config-personal-app-gnuplot.org): Gnuplot integration.
-   [config-personal-app-image-viewer.org](config-personal-app-image-viewer.org): Image viewing settings.
-   [config-personal-app-jujutsu.org](config-personal-app-jujutsu.org): Jujutsu (`jj`) version control integration.
-   [config-personal-app-pandoc.org](config-personal-app-pandoc.org): Pandoc integration.
-   [config-personal-app-rss.org](config-personal-app-rss.org): RSS reader configuration (Elfeed).
-   [config-personal-app-typing.org](config-personal-app-typing.org): Typing practice tools.
-   [config-personal-app-vc.org](config-personal-app-vc.org): Built-in Version Control (`vc`) settings.
