# Composable prose linter

Standalone standard-library Python linter that checks Markdown, Org-mode, email
drafts, issue descriptions, and commit or changelist descriptions by composing
an in-process structural and safety engine with isolated Vale v3 style rules and
Harper CLI grammar and spelling checks.

## Architecture and layout

The linter runs a deterministic multi-stage pipeline with zero third-party
Python dependencies. It first masks non-prose regions (code blocks, drawers,
tables, metadata, email headers, quoted replies, commit comments, and inline
code spans) in a length-preserving pass, then runs structural and safety rules
in Python, and finally invokes isolated Vale v3 and Harper CLI subprocesses.

When Vale is available via the `LINT_PROSE_VALE_BIN` override (which disables
fallback when non-blank), your search path, the user local bin directory, or
configured fallback binary names, the engine builds a temporary workspace with
symlinked styles and vocabularies, strips inherited Vale environment variables,
and runs Vale with global configuration disabled so host configs cannot inject
unrequested rules.

When Harper CLI is available via `LINT_PROSE_HARPER_BIN` (which disables
fallback when non-blank), your search path, the user local bin directory, or
configured fallback binary names, the engine prepares line-and-column-preserving
Markdown views that project Org-mode syntax and configured mask patterns. It
stages an ephemeral merged user dictionary beside an empty file-dictionary
directory, then runs one batched Harper CLI invocation per run without parallel
file processing. If Vale or Harper CLI is absent, the linter degrades cleanly
and records the skipped backend in JSON metadata.

| Path | Purpose |
| :--- | :--- |
| `lint_prose.py` | Executable CLI (`python3 -S -B`), symlinked to `~/.local/bin/lint_prose` by `scripts/config/setup_env.sh`, and public Python facade. |
| `models.py` | Frozen dataclasses, syntax and zone enums, and result types (`SCHEMA_VERSION = "1"`). |
| `config.py` | Typed JSON loader, overlay discovery and deep-merge, regex compilation, and mtime cache. |
| `mask_blocks.py` | Block-level Markdown scanner, inline directive parser, and commit trailer locator. |
| `mask_inline.py` | Inline Markdown masker (code spans, links, tables, URLs), email and commit pre-maskers, and shared masking helpers. |
| `mask_org.py` | Length-preserving Org-mode masker (drawers, blocks, `:noexport:`, tables, links, citations, and verbatim spans). |
| `rules_patterns.py` | Configurable safety, channel-fence, dismissive-triage, shortlink-collision, and backticked-prose checks. |
| `rules_structure.py` | Structural prose checks (code-span density, typography, bold-colon walls, bold-label echoes, nested list depth, footnotes, details layering, and document stats). |
| `rules_acronyms.py` | Unexpanded acronym and reverse-definition (`ACR (Full Name)`) checks honoring known acronyms, overlay vocabularies, and glossaries. |
| `rules_cl.py` | Commit and changelist hygiene (subject length, banned section headers, and footer tag placement). |
| `vale.py` | Ephemeral `.vale.ini` staging, `--no-global` subprocess execution, and JSON output parsing. |
| `harper.py` | Ephemeral dictionary staging, same-length Org-to-Markdown projection, batched `harper-cli` execution, and post-filters. |
| `engine.py` | Syntax resolution, rule composition root, Vale input blanking, and text or JSON formatters. |
| `profiles.json` | Base profile thresholds (`human-doc`, `bug`, `cl-desc`, `non-technical`, `chat`, `review`, `agent-spec`, `notes`) and generic safety rules. |
| `core_test.py` | Pure standard-library unit tests covering masking, rules, overlays, and CLI behavior. |
| `testdata/*` | Generic golden regression corpus fixtures and precision/recall manifest. |

## Supported syntaxes

Automatic syntax detection inspects the filename (or logical stdin filename)
and selects the matching masker. You can also choose a syntax explicitly with
the syntax flag.

| Syntax | Auto-detected inputs | Non-prose regions masked |
| :--- | :--- | :--- |
| `markdown` | Default for `.md` and unrecognized names | YAML/TOML frontmatter, fenced code, HTML blocks, reference defs, tables, inline code, links, URLs. |
| `org` | `.org` files | Drawers, source/example/comment/export/dynamic/quote blocks, `:noexport:` subtrees, fixed-width lines, `#+` keywords (keeping `#+title:`/`#+subtitle:`), tables, citations, link targets, verbatim/code spans. |
| `email` | Explicit `--syntax=email` | Mail headers through `--text follows this line--`, attachment directives (`<#part>`, `<#secure>`), `>` quoted replies, trailing `-- ` signatures. |
| `commit` | `COMMIT_EDITMSG`, `MERGE_MSG`, `SQUASH_MSG`, `TAG_EDITMSG`, `*.jjdescription` | `JJ:` lines, single-`#` comment lines, and `>8` diff-scissor sections through end of file. |

## Usage

Invoke via the local symlink or directly with isolated Python to skip
site-customization startup overhead:

```bash
python3 -S -B ~/proj/dotfiles/config/ai/lint_prose/lint_prose.py \
  --profile=human-doc path/to/doc.org
```

Pass `-` (or omit file arguments) to read from standard input. Exit codes are 0
when clean, 1 when findings meet the active severity threshold, and 2 on
usage, configuration, or I/O errors.

| Flag | Purpose |
| :--- | :--- |
| `--profile=NAME` | Selects surface thresholds and enabled rules from base (`human-doc`, `bug`, `cl-desc`, `non-technical`, `chat`, `review`, `agent-spec`, `notes`) or overlay-defined profiles (default: `human-doc`). |
| `--syntax=auto\|markdown\|org\|email\|commit` | Selects the masker explicitly instead of inferring from filename (default: `auto`). |
| `--stdin-filename=NAME` | Assigns a logical filename to single `-` stdin input for `auto` syntax detection and diagnostic output. |
| `--no-required-footers` | Skips required final footer tag checks on `cl-desc` (useful for human-authored commit buffers). |
| `--no-vale` | Skips the Vale subprocess backend. |
| `--no-harper` | Skips the Harper CLI grammar and spelling backend. |
| `--safety-only` | Runs non-overridable safety rules (plus required footers on `cl-desc` unless `--no-required-footers` is set). |
| `--strict` | Exits with status 1 on warnings in addition to errors. |
| `--style-as-info` | Downgrades advisory voice and style findings to `info` while keeping safety, leak, and broken-rendering syntax findings at `error` severity. |
| `--baseline=N` | Allows up to `N` overridable failing findings (non-overridable safety errors always fail). |
| `--disable=RULES` | Suppresses overridable rule IDs (comma-separated or repeatable; non-overridable safety rules cannot be disabled). |
| `--glossary=TERMS_OR_FILE` | Supplies a custom project glossary file or comma-separated terms (repeatable; `LINT_PROSE_GLOSSARY_PATH` or `~/.config/lint_prose/glossary.txt` is also loaded when present). |
| `--stats` | Prints a one-line summary (`words`, `backticks/100w`, `sentence P50/P90`, and finding counts) in text output and adds `stats` to JSON output. |
| `--format=text\|json` | Prints human-readable diagnostics or version-1 JSON output with `skipped_backends` metadata. |
| `--overlay=DIR` | Overrides overlay auto-discovery; pass an existing empty directory (not `""`) to run without any overlay. |

## Overlays

Local overlays extend base profiles, register additional overlay-only profiles,
and add Vale styles without modifying upstream rules. An overlay directory may
contain optional JSON profile overrides or additions (deep-merged into base
profiles) and optional Vale style or vocabulary directories.

Auto-discovery checks four sources in priority order and stops at the first
match:

| Priority | Source | Notes |
| :--- | :--- | :--- |
| 1 | `--overlay=DIR` | Explicit CLI flag; pass an existing empty directory to disable overlays. |
| 2 | `LINT_PROSE_OVERLAY_DIR` | Environment variable pointing to an overlay directory. |
| 3 | `work_overlay/` | Sibling directory next to the package (contains optional `overlay.json` and `vale_styles/`). |
| 4 | `~/.config/lint_prose/overlay` | Host-local user overlay directory. |

## Personal glossary

Place machine-local approved terms and acronyms (one per line; blank lines and
hash comments are ignored) in `~/.config/lint_prose/glossary.txt`, or override
its location with `LINT_PROSE_GLOSSARY_PATH`. The linter loads that file on
every run alongside any explicit glossary flags and stages those terms into
ephemeral Vale and Harper vocabularies. For Harper, the staged dictionary also
merges `~/.config/harper-ls/dictionary.txt`, overlay accept lists, and known
acronyms.

## Testing

Run the pure unit test suite and the end-to-end Vale and Harper integration
suite (note that the package intentionally omits an init file, so run the module
via the parent directory on the Python module search path):

```bash
PYTHONPATH=~/proj/dotfiles/config/ai python3 -S -B -m unittest lint_prose.core_test -v
python3 -B -m unittest discover -s ~/proj/dotfiles/scripts/tests -p 'lint_prose_test.py' -v
```
