# Composable prose linter

Standalone standard-library Python linter for Markdown, Org-mode, email drafts,
issue descriptions, and commit or changelist descriptions. It composes an
in-process structural and safety engine with isolated Vale style rules and
Harper CLI grammar and spelling checks.

## Architecture

The linter runs a deterministic multistage pipeline with zero third-party Python
dependencies. It masks non-prose regions in a length-preserving pass, splits the
remaining prose into a shared intermediate representation (IR) of paragraphs and
sentences, runs structural and safety checks in Python, and invokes isolated
Vale and Harper CLI subprocesses when their binaries are available.

Cluster              | Scope and responsibility
:------------------- | :--------------------------------------------------------
Core and config      | `models`, `config`, `profiles.json` (merge, `extends`)
Maskers and prose IR | `mask_*`, `prose_ir` (masking, paragraphs, sentences)
Rules                | `rules_*` (safety, typography, density, lists, acronyms)
Backends             | `vale`, `harper`, `vale_styles/` (isolated CLI runners)
Engine and CLI       | `engine`, `lint_prose` (`LintOptions`, JSON and text CLI)

See [the contributor guide](AGENTS.md) for layer boundaries, external consumer
contracts, false-positive debugging steps, and test commands.

Vale resolves from the `LINT_PROSE_VALE_BIN` override (which disables fallback
when non-blank), your search path, the user local bin directory, or configured
fallback binary names. When available, the engine stages a temporary workspace
with symlinked styles and vocabularies, strips inherited Vale environment
variables, and runs Vale with global configuration disabled.

Harper CLI resolves from the `LINT_PROSE_HARPER_BIN` override (which disables
fallback when non-blank), your search path, the user local bin directory, or
configured fallback binary names. When available, the engine prepares
line-and-column-preserving Markdown views that project Org-mode syntax and
configured mask patterns, stages a merged user dictionary beside an empty
file-dictionary directory, and runs one batched invocation without parallel file
processing.

If either binary is absent, the linter degrades cleanly and records the skipped
backend in JSON metadata.

## Supported syntax modes

Automatic syntax detection inspects the filename (or logical standard input
filename) and selects the matching masker. You can also select a syntax mode
explicitly with the syntax flag.

- Markdown (the default, for .md files): front matter, fences, HTML comments,
  table separators, code, and links
- Org-mode (.org files): drawers, blocks, noexport subtrees, tables, citations,
  and code
- Email (only with `--syntax=email`): headers, MIME Meta Language (MML) tags,
  quoted replies, and signatures
- Commit (commit buffers and jj description files): jj instruction lines, hash
  comments, and scissors lines

## Usage

Invoke via the local symlink or directly with isolated Python to skip
site-customization startup overhead:

```bash
python3 -S -B ~/proj/dotfiles/config/ai/lint_prose/lint_prose.py \
  --profile=human-doc path/to/doc.org
```

Pass a dash (or omit file arguments) to read from standard input. Exit codes are
0 when clean, 1 when findings meet the active severity threshold, and 2 on
usage, configuration, or file errors. Base profiles include human-doc, bug,
cl-desc, non-technical, chat, review, agent-spec, and notes.

Flag                       | Purpose
:------------------------- | :--------------------------------------------------
`--profile=NAME`           | Base or overlay profile (default: `human-doc`)
`--syntax=MODE`            | `auto`, `markdown`, `org`, `email`, or `commit`
`--stdin-filename=NAME`    | Logical filename for `-` stdin detection and output
`--no-required-footers`    | Skip required final footer tags on `cl-desc`
`--no-vale`                | Skip the Vale subprocess backend
`--no-harper`              | Skip the Harper CLI grammar and spelling backend
`--safety-only`            | Run non-overridable safety rules and CL footers
`--strict`                 | Exit 1 on warnings in addition to errors
`--style-as-info`          | Style findings to `info`; safety and syntax strict
`--baseline=N`             | Allow up to `N` overridable failing findings
`--disable=RULES`          | Suppress overridable rule IDs (repeatable)
`--glossary=TERMS_OR_FILE` | Extra glossary file or comma-separated terms
`--stats`                  | Append word, backtick, sentence, and count metrics
`--format=text\|json`      | Text diagnostics or version-1 JSON with skip info
`--overlay=DIR`            | Override overlay discovery (see below)

## Overlays and profiles

Local overlays extend base profiles, register overlay-only profiles, and add
Vale styles or vocabularies without editing upstream rules. Any profile in base
or overlay configuration may inherit from a single parent via the `extends` key
(cycle-checked and deep-merged) and suppress advisory Python, Vale, or Harper
rules via `disabled_rules` (safety rules always stay active).

Auto-discovery checks four sources in priority order and stops at the first
match:

Priority | Source                         | Notes
:------- | :----------------------------- | :-----------------------------------
1        | `--overlay=DIR`                | Explicit flag (see below)
2        | `LINT_PROSE_OVERLAY_DIR`       | Environment variable override
3        | `work_overlay/`                | Sibling dir (`overlay.json`, styles)
4        | `~/.config/lint_prose/overlay` | Host-local user overlay directory

To disable overlays, pass the overlay flag the path of an existing empty
directory. An empty flag value does not disable overlays; it falls through to
the next discovery source.

## Personal glossary

Place machine-local approved terms and acronyms (one per line; the loader skips
blank lines and hash comments) in `~/.config/lint_prose/glossary.txt`, or point
`LINT_PROSE_GLOSSARY_PATH` at another file. The linter loads that file alongside
any explicit glossary flags and stages those terms into ephemeral Vale and
Harper vocabularies. For Harper, the staged dictionary also merges
`~/.config/harper-ls/dictionary.txt`, overlay accept lists, and known acronyms.

## Testing

Run the full repository validation script (which executes all pure-stdlib
package suites under isolated Python, end-to-end Vale and Harper canaries, and
secret-hook checks), or run individual suites directly:

```bash
~/proj/dotfiles/scripts/check.sh
PYTHONPATH=~/proj/dotfiles/config/ai python3 -S -B -m unittest lint_prose.engine_cli_test -v
python3 -B -m unittest discover -s ~/proj/dotfiles/scripts/tests -p 'lint_prose_test.py' -v
```
