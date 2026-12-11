# Personal Dotfiles Agent Guidelines

Public repository (`github.com/cashpw/dotfiles`) for personal shell configs, scripts, systemd user units, and Doom Emacs configuration.

## Public GitHub privacy boundary

This repository is public. The rule is **no corporate secrets**, not a blanket ban on corp-compatible tooling:

-   **Never commit**: proprietary internal repo paths or build targets, internal product/service codenames or presubmit clusters, real internal bug/CL/doc/screenshot IDs, internal review groups, corporate hostnames or internal domains, CitC workspace paths, employer email addresses, credentials/API keys, or local VCS state (`config/jj/{repos,workspaces}/`).
-   **Allowed**: corp-compatible scripts and binary wrappers (`snipit`, `gcert`, `jj piper`, guarded `notify_self`), parameterized hostnames (`$CLOUDTOP_HOST` set in `~/.config/dotfiles-local/` or `~/.config/zsh-work.zsh`), and personal/generic AI prompts, rules, skills, and doc templates in `config/ai/{prompts,rules,skills,doc-templates}` (keep corp-only harnesses and real internal example packs in machine-local overlays).
-   Keep repo-local Git identity set in `.git/config`: `user.name = Cash Prokop-Weaver` and `user.email = cashbweaver@gmail.com`.
-   Tracked `.githooks/{pre-commit,pre-push}` (installed via `git config core.hooksPath .githooks` in `./install`) block commits and pushes containing non-personal author/committer emails, forbidden local state paths, or corporate secret patterns in diffs or commit messages. Optional machine-local regexes may be placed in an untracked blocklist file (`~/.config/dotfiles-local/secret-patterns`, overridable via `$DOTFILES_LOCAL_SECRET_PATTERNS`, one extended regex per line, `#` comments ignored) so employer-specific codenames stay out of public git history. Plain lines match case-insensitively across all files and commit messages; optional prefixes narrow scope or case matching: `cs:` (global, case-sensitive), `ai:` (`config/ai/` and `gemini/` files only, case-insensitive), and `ai-cs:` (`config/ai/` and `gemini/` files only, case-sensitive).
-   Keep host-specific ignore rules in `.git/info/exclude`, not in tracked `.gitignore`.

## Entry point, verification, and local overlays

-   `./install`: Dotbot entry point that updates submodules, configures `.githooks`, creates symlinks declared in `install.conf.yaml`, and runs `scripts/config/setup_env.sh`.
-   `./scripts/check.sh`: Repo health check (submodules, shell syntax/shellcheck, Doom transclusion anchors, Lisp ERT tests, desktop entry validation, secret-hook tests).
-   **Local shell/environment overlay**: If `~/.config/dotfiles-local/setup_env.sh` exists and is executable, `scripts/config/setup_env.sh` runs it after linking personal defaults so host-specific settings and corp prompt overlays stay outside this repository.
-   **Local Doom Emacs overlay**: `~/.config/doom-local/` (overridable via `$DOOM_LOCAL_DIR`) may provide optional `init-local.el`, `packages-local.el`, `config-local.el`, and `lisp/` layered on top of personal Doom config (`config/doom/config.org`).

## Subdirectory guides

-   When editing Doom Emacs literate configs, Lisp libraries, or blog publishing tooling, read [config/doom/AGENTS.md](config/doom/AGENTS.md).
-   When editing the prose linter (`config/ai/lint_prose/`), read [config/ai/lint_prose/AGENTS.md](config/ai/lint_prose/AGENTS.md).
-   When editing `systemd --user` timers or services, read [config/systemd/AGENTS.md](config/systemd/AGENTS.md).
