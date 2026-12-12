# Prose linter contributor guide

Contributor architecture and workflow rules for `config/ai/lint_prose/`.
`README.md` stays at CLI and user altitude (flags, syntaxes, overlays,
glossary); this file holds contributor boundaries and debugging steps.

## Where does new code go?

Change                   | Destination
:----------------------- | :--------------------------------------------
Regex or safety rule     | `profiles.json` (or overlay `overlay.json`)
Phrase or voice rule     | `config/vale/styles/cashpw/*.yml`
Grammar or spelling tune | `harper_*` keys in `profiles.json` or overlay
Stateful prose/structure rule | `rules_prose.py` / `rules_structure.py` (using `prose_ir.py`) wired in `engine.py`
New surface profile      | `profiles` map in `profiles.json` or overlay

Keep host- or work-specific rules, vocabularies, and profiles inside external
overlays (`overlay.json` and `vale_styles/`) instead of branching environment
logic in shared modules.

## Debug a false positive in 30 seconds

1.  Check the rule-ID prefix: `cashpw.*` or `work.*` comes from Vale YAML,
    `harper.*` comes from Harper or Org projection (`harper.py`), and kebab-case
    IDs come from Python `rules_*.py`.
2.  Isolate host state: run with
    `--no-vale --no-harper --overlay=<empty-dir> --format=json` and unset
    `LINT_PROSE_GLOSSARY_PATH` so host overlays and glossaries cannot inject
    rules or terms.
3.  Inspect masked views (`uncommented_lines`, `prose_lines`, `zones`,
    `headings`) before editing a rule. When non-prose syntax (code, links,
    drawers, comments, or quotes) leaks into prose, fix it in `mask_blocks.py`,
    `mask_inline.py`, or `mask_org.py` rather than patching the rule. Fix CL
    trailer and footer detection in `rules_cl.py`.
4.  Add a minimal regression test in the owning suite (and a golden corpus case
    when cross-cutting).

## External consumer boundaries

-   `config/doom/lisp/cashpw-prose.el` reads `profiles.json` as the single
    source of truth for profile names and thresholds; keep schema changes
    backward-compatible with that reader.
-   Downstream hook and overlay callers import `lint_prose.lint_text` and
    `lint_prose.load_config` in-process under `python3 -S -B` via synthetic
    namespace packages. Keep `--safety-only` cold starts fast by deferring
    optional imports (`mask_org`, `prose_ir`, `rules_prose`, `rules_structure`,
    `rules_acronyms`, `rules_cl`, `vale`, `harper`, `argparse`, `shutil`,
    `subprocess`, `tempfile`). Never import `mask_org` from `prose_ir` or any
    `rules_*` module so Markdown runs skip loading Org masking.
-   Keep every module in this package pure Python standard library with relative
    intra-package imports so upstream syncing works without external
    dependencies.

## Package layout and testing (PEP 420)

-   This directory intentionally omits `__init__.py` (PEP 420 namespace package)
    so synced files stay compatible with build systems that auto-generate
    package init files and disallow checked-in `__init__.py` files. Do not
    create `__init__.py` here.
-   Python 3.13 `unittest discover` skips PEP 420 namespace packages without
    `__init__.py`. Run package tests explicitly by module name with isolated
    bytecode-free Python:

    ```bash
    PYTHONPATH="$HOME/proj/dotfiles/config/ai" python3 -S -B -m unittest \
      lint_prose.<module>
    ```
-   Route structural unit tests through `test_support.lint_structural` (which
    disables Vale, Harper, host overlays, and host glossaries by default) and
    build executable stubs with POSIX `/bin/sh` via
    `test_support.make_exec_stub`.
-   Treat `architecture_test.py` as the executable authority for module layers,
    pure-core zero-I/O boundaries, `--safety-only` deferred imports, and test
    hermeticity rules. Register every new production module in
    `architecture_test.MODULE_LAYERS`.
-   Run `./scripts/check.sh` to execute all `lint_prose/*_test.py` modules under
    `python3 -S -B` alongside `scripts/tests/lint_prose_test.py` and the
    secret-hook checks.
-   In a downstream synced mirror of this directory, `./scripts/check.sh` does
    not exist: follow the mirror's `README.md` or any sibling overlay
    `README.md` for test commands, and land synced-file edits upstream first so
    the next sync does not overwrite them.
