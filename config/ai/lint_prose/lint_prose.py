#!/usr/bin/env python3
"""Composable personal prose linter CLI and public library facade.

Pure Python standard library package that runs directly as a CLI, imports
in-process from hooks and tests, and supports data-driven local overlays
without coupling to any specific repository layout.
"""

from collections.abc import Sequence
import dataclasses
import json
import os
import sys
import types
from typing import TYPE_CHECKING, TextIO

if TYPE_CHECKING:
  import argparse  # pylint: disable=g-import-not-at-top


def _resolve_base_dir() -> str:
  """Returns the directory containing `profiles.json`, supporting symlinks."""
  local_dir = os.path.dirname(os.path.abspath(__file__))
  if os.path.isfile(os.path.join(local_dir, 'profiles.json')):
    return local_dir
  return os.path.dirname(os.path.realpath(__file__))


def _bootstrap_standalone_package() -> None:
  """Registers a synthetic package when executed directly as a script."""
  pkg_name = '_lint_prose_standalone'
  if pkg_name not in sys.modules:
    pkg = types.ModuleType(pkg_name)
    pkg.__package__ = pkg_name
    pkg.__path__ = [_resolve_base_dir()]
    sys.modules[pkg_name] = pkg
  sys.modules[__name__].__package__ = pkg_name


if not __package__:
  _bootstrap_standalone_package()

# Relative imports keep synced dotfiles free of work-internal prefixes.
from . import config  # pylint: disable=g-import-not-at-top
from . import engine  # pylint: disable=g-import-not-at-top
from . import mask_inline  # pylint: disable=g-import-not-at-top
from . import models  # pylint: disable=g-import-not-at-top

SCHEMA_VERSION = models.SCHEMA_VERSION
SUPPORTED_PROFILES = models.SUPPORTED_PROFILES
SUPPORTED_SYNTAXES = models.SUPPORTED_SYNTAXES
DEFAULT_VALE_TIMEOUT_S = models.DEFAULT_VALE_TIMEOUT_S
DEFAULT_HARPER_TIMEOUT_S = models.DEFAULT_HARPER_TIMEOUT_S
DocumentStats = models.DocumentStats
Finding = models.Finding
LintOptions = models.LintOptions
LintResult = models.LintResult
CompiledConfig = models.CompiledConfig
MaskedDocument = models.MaskedDocument
LineZone = models.LineZone
PatternScope = models.PatternScope
mask_markdown = mask_inline.mask_markdown
parse_config = config.parse_config
load_config = config.load_config
load_glossary_terms = config.load_glossary_terms
parse_disabled_rules = config.parse_disabled_rules
lint_text = engine.lint_text
lint_files = engine.lint_files


def mask_org(
    source_text: str, filename: str = '<stdin>'
) -> models.MaskedDocument:
  """Parses and masks Org-mode text into a `MaskedDocument`."""
  from . import mask_org as mask_org_lib  # pylint: disable=g-import-not-at-top

  return mask_org_lib.mask_org(source_text, filename)


def format_result_json(result: models.LintResult) -> str:
  """Serializes a `LintResult` to the JSON v1 schema string.

  Args:
    result: Aggregated lint result.

  Returns:
    Pretty-printed JSON string matching schema version `'1'`.
  """
  counts = {'errors': 0, 'warnings': 0, 'info': 0}
  severity_keys = {'error': 'errors', 'warning': 'warnings', 'info': 'info'}
  for finding in result.findings:
    counts[severity_keys.get(finding.severity, 'info')] += 1
  payload: dict[str, object] = {
      'version': models.SCHEMA_VERSION,
      'profile': result.profile,
      'backends': list(result.backends),
      'skipped_backends': dict(result.skipped_backends),
      'ok': result.ok,
      'counts': counts,
      'findings': [finding.to_dict() for finding in result.findings],
  }
  if result.stats is not None:
    payload['stats'] = dataclasses.asdict(result.stats)
  return json.dumps(payload, indent=2)


def format_result_text(result: models.LintResult) -> str:
  """Formats a `LintResult` as human-readable diagnostic lines.

  Args:
    result: Aggregated lint result.

  Returns:
    Newline-separated diagnostic lines (plus an optional `stats:` line when
    `result.stats` is populated), or empty string when clean and stats were not
    requested.
  """
  lines: list[str] = []
  for finding in result.findings:
    lines.append(
        f'{finding.file}:{finding.line}:{finding.col}: '
        f'{finding.severity.upper()} [{finding.rule}] ({finding.backend}) '
        f'{finding.message}'
    )
    if finding.fix:
      lines.append(f'  fix: {finding.fix}')
  if result.stats is not None:
    stats = result.stats
    lines.append(
        f'stats: {stats.words} words, '
        f'{stats.backticks_per_100w:.2f} backticks/100w, '
        f'sentence P50/P90 {stats.sentence_words_p50}/'
        f'{stats.sentence_words_p90}w, '
        f'{stats.errors} errors, {stats.warnings} warnings, {stats.info} info'
    )
  return '\n'.join(lines)


def _build_arg_parser() -> 'argparse.ArgumentParser':
  """Builds the CLI `ArgumentParser` with lazy `argparse` import."""
  import argparse  # pylint: disable=g-import-not-at-top

  parser = argparse.ArgumentParser(
      prog='lint_prose',
      description=(
          'Composable prose linter (structural/safety + Vale + Harper).'
      ),
  )
  parser.add_argument(
      '--profile',
      default='human-doc',
      help='Lint profile from base or overlay config (default: human-doc).',
  )
  parser.add_argument(
      '--syntax',
      choices=('auto', 'markdown', 'org', 'email', 'commit'),
      default='auto',
      help='Document syntax parser (default: auto).',
  )
  parser.add_argument(
      '--stdin-filename',
      default=None,
      help='Logical filename for stdin ("-") input (for auto syntax/output).',
  )
  parser.add_argument(
      '--format',
      choices=('text', 'json'),
      default='text',
      help='Output format (default: text).',
  )
  parser.add_argument(
      '--strict',
      action='store_true',
      help='Exit 1 on warnings as well as errors.',
  )
  parser.add_argument(
      '--style-as-info',
      action='store_true',
      help=(
          'Downgrade advisory voice and style findings to info while keeping '
          'safety, leak, and broken-rendering syntax errors strict.'
      ),
  )
  parser.add_argument(
      '--baseline',
      type=int,
      default=None,
      metavar='N',
      help=(
          'Allow up to N overridable failing findings '
          '(non-overridable safety errors always fail).'
      ),
  )
  parser.add_argument(
      '--disable',
      action='append',
      default=[],
      metavar='RULES',
      help=(
          'Rule ID(s) to suppress (comma-separated or repeatable; '
          'non-overridable safety rules cannot be disabled).'
      ),
  )
  parser.add_argument(
      '--glossary',
      action='append',
      default=[],
      metavar='TERMS_OR_FILE',
      help=(
          'Custom glossary file or comma-separated terms (repeatable; '
          '~/.config/lint_prose/glossary.txt is also loaded when present).'
      ),
  )
  parser.add_argument(
      '--stats',
      action='store_true',
      help=(
          'Include a summary of words, backticks/100w, sentence P50/P90, '
          'and finding counts.'
      ),
  )
  parser.add_argument(
      '--safety-only',
      action='store_true',
      help=(
          'Run non-overridable Python safety rules '
          '(including required CL footers on cl-desc).'
      ),
  )
  parser.add_argument(
      '--no-required-footers',
      action='store_true',
      help='Skip required final footer tag checks on cl-desc.',
  )
  parser.add_argument(
      '--no-vale',
      action='store_true',
      help='Skip the Vale backend.',
  )
  parser.add_argument(
      '--no-harper',
      action='store_true',
      help='Skip the Harper grammar and spelling backend.',
  )
  parser.add_argument(
      '--overlay',
      default=None,
      help='Optional overlay dir (overlay.json + vale_styles).',
  )
  parser.add_argument(
      'files',
      nargs='*',
      help='Files to lint, or "-" for stdin (default: stdin).',
  )
  return parser


def _write_cli_output(
    result: models.LintResult,
    output_format: str,
    stdout: TextIO,
    stderr: TextIO,
) -> int:
  """Writes formatted lint output and skip notices, returning exit code."""
  for backend, reason in result.skipped_backends.items():
    detail = result.skipped_backend_details.get(backend, '')
    suffix = f'; {detail}' if detail else ''
    stderr.write(f'lint_prose: skipped {backend} ({reason}{suffix})\n')
  if output_format == 'json':
    stdout.write(format_result_json(result) + '\n')
  elif rendered := format_result_text(result):
    stdout.write(rendered + '\n')
  return 0 if result.ok else 1


def main(argv: Sequence[str] | None = None) -> int:
  """Runs the `lint_prose` CLI and returns an exit code.

  Args:
    argv: Explicit argument list to parse, or None to read `sys.argv[1:]`.

  Returns:
    Exit code 0 when clean, 1 when lint errors (or warnings under `--strict`)
    are reported, or 2 on argument, I/O, or configuration errors.
  """
  parser = _build_arg_parser()
  try:
    args = parser.parse_args(argv)
  except SystemExit as err:
    return int(err.code) if isinstance(err.code, int) else 2

  options = LintOptions(
      profile=args.profile,
      syntax=args.syntax,
      strict=args.strict,
      safety_only=args.safety_only,
      require_footers=not args.no_required_footers,
      use_vale=not args.no_vale,
      use_harper=not args.no_harper,
      overlay_dir=args.overlay,
      disabled_rules=tuple(args.disable),
      baseline=args.baseline,
      glossary_terms=tuple(args.glossary),
      include_stats=args.stats,
      style_as_info=args.style_as_info,
  )
  try:
    result = lint_files(
        args.files or ('-',),
        stdin_filename=args.stdin_filename,
        options=options,
    )
  except (OSError, ValueError) as err:
    sys.stderr.write(f'lint_prose: error: {err}\n')
    return 2
  return _write_cli_output(result, args.format, sys.stdout, sys.stderr)


if __name__ == '__main__':
  sys.exit(main())
