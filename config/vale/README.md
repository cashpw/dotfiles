# Vale configuration and personal styles

Personal Vale v3 style rules and legacy standalone Vale configuration.

## Layout and usage

The composable prose linter loads only the personal rule pack under this
directory through an isolated temporary configuration. It passes global-config
disabling and strips inherited Vale environment variables so third-party packs
configured in the legacy root config never leak into automated or editor checks.

| Path | Role |
| :--- | :--- |
| `styles/cashpw/*.yml` | Personal Vale v3 rules (AI phrasing, headings, acronyms, transitions, nominalizations, punctuation) loaded by `config/ai/lint_prose/` with `--no-global`. |
| `.vale.ini` | Legacy standalone Vale config referencing third-party packs under `styles/` (`proselint`, `write-good`, `alex`, `Readability`, and related packs); ignored by `lint_prose`. |
| `styles/` | Installed third-party pack directories alongside `cashpw/`. |
| `~/.local/bin/vale` | Pinned Vale v3 executable installed by `scripts/config/install_vale.sh`. |

## Installing Vale

Install the pinned Vale v3 binary into the user local bin directory with
SHA-256 verification:

```bash
bash ~/proj/dotfiles/scripts/config/install_vale.sh
```

The prose linter detects the installed binary automatically when Vale is not
already on your search path.
