"""Isolated Vale backend planning, workspace staging, and JSON parsing."""

from collections.abc import Iterator, Mapping, Sequence
import contextlib
import dataclasses
import json
import os
import re
import subprocess
import tempfile
import types

from . import config as config_loader
from . import mask_blocks
from . import models

_VALE_BIN_ENV_VAR = 'LINT_PROSE_VALE_BIN'
# Paired with `--no-global` so host `~/.vale.ini` or exported env vars cannot
# inject unrequested styles into deterministic ephemeral Vale invocations.
_VALE_ENV_STRIP: frozenset[str] = frozenset(
    {'VALE_CONFIG_PATH', 'VALE_STYLES_PATH'}
)
_VALE_SEVERITY_MAP: Mapping[str, models.Severity] = types.MappingProxyType(
    {'error': 'error', 'warning': 'warning', 'suggestion': 'info'}
)
_VALE_REGEX_META_RE = re.compile(r'([\\.+*?()|[\]{}^$])')
_VALE_BLANK_ZONES = (
    models.LineZone.FENCE | models.LineZone.QUOTE | models.LineZone.NOEXPORT
)


@dataclasses.dataclass(frozen=True, slots=True)
class ValeSession:
  """Staged ephemeral Vale configuration reusable across a batch of files."""

  vale_bin: str
  ini_path: str
  env: Mapping[str, str]


def describe_rejected_vale_override(vale_bin: str | None = None) -> str:
  """Returns a diagnostic when an explicit or env Vale override is unusable."""
  return config_loader.describe_rejected_binary_override(
      vale_bin, arg_name='vale_bin', env_var=_VALE_BIN_ENV_VAR
  )


def resolve_vale_binary(
    vale_bin: str | None = None,
    *,
    fallback_names: Sequence[str] = (),
) -> str | None:
  """Resolves an executable Vale binary from override, env, `PATH`, or local.

  Resolution order:
    1. Explicit `vale_bin` argument (expands `~`; returns None if
       non-executable; no fallback).
    2. `LINT_PROSE_VALE_BIN` environment variable when non-empty after stripping
       whitespace (expands `~`; returns None if non-executable; no fallback).
    3. Each name in `('vale', *fallback_names)` in order, checking
       `shutil.which(name)` and then `~/.local/bin/<name>`.

  Args:
    vale_bin: Explicit path to a Vale binary, or None to check environment and
      search paths.
    fallback_names: Optional ordered executable names searched after `'vale'`.

  Returns:
    Path to an executable Vale binary, or None when none is found.
  """
  return config_loader.resolve_backend_binary(
      vale_bin,
      env_var=_VALE_BIN_ENV_VAR,
      default_name='vale',
      fallback_names=fallback_names,
  )


def resolve_base_styles_dir(base_dir: str) -> str | None:
  """Resolves the `cashpw` Vale styles directory, or None if absent."""
  candidates = (
      os.path.join(base_dir, 'vale_styles', 'cashpw'),
      os.path.normpath(
          os.path.join(base_dir, '..', '..', 'vale', 'styles', 'cashpw')
      ),
      os.path.expanduser(
          os.path.join('~', '.config', 'vale', 'styles', 'cashpw')
      ),
  )
  for candidate in candidates:
    if os.path.isdir(candidate):
      return os.path.realpath(candidate)
  return None


def build_vale_env(
    base_env: Mapping[str, str] | None = None,
) -> Mapping[str, str]:
  """Returns a copy of `base_env` stripped of host Vale override variables.

  Args:
    base_env: Source environment mapping to copy, or None to copy `os.environ`.

  Returns:
    Environment mapping with host Vale override variables removed.
  """
  source = os.environ if base_env is None else base_env
  return {
      key: value for key, value in source.items() if key not in _VALE_ENV_STRIP
  }


def render_vale_ini(
    enabled_styles: Sequence[str],
    vocab_names: Sequence[str],
    disabled_rules: Sequence[str],
) -> str:
  """Renders a deterministic `.vale.ini` configuration string."""
  lines = ['StylesPath = styles', 'MinAlertLevel = suggestion']
  if vocab_names:
    lines.append(f'Vocab = {", ".join(vocab_names)}')
  lines.extend([
      '',
      '[*]',
      f'BasedOnStyles = {", ".join(enabled_styles)}',
      *(f'{rule} = NO' for rule in disabled_rules),
  ])
  return '\n'.join(lines) + '\n'


def prepare_vale_input(
    doc: models.MaskedDocument,
    *,
    cl_footer_spans: models.ClFooterSpans | None = None,
) -> str:
  """Prepares text for Vale stdin, blanking selected zones and CL footers.

  Always blanks `FRONTMATTER` lines so YAML frontmatter never leaks into
  Vale across any syntax. For `org`, `email`, and `commit` syntaxes, also
  blanks lines marked with `FENCE`, `QUOTE`, or `NOEXPORT` (leaving
  `HORIZONTAL_RULE` and `SETEXT_UNDERLINE` intact). When `cl_footer_spans` is
  provided, also blanks ignored trailers, footer lines, `DETAILS` zones, and
  `KEY=value` lines.

  Args:
    doc: Masked document to prepare for Vale.
    cl_footer_spans: Located CL trailer/footer spans, or None when not linting a
      CL description. For Markdown without frontmatter and
      `cl_footer_spans=None`, returns `doc.source_text` unchanged.

  Returns:
    Text buffer to pass on Vale stdin with 1-based line numbers preserved.
  """
  blank_non_prose = doc.syntax in ('org', 'email', 'commit')
  has_frontmatter = any(
      zone & models.LineZone.FRONTMATTER for zone in doc.zones
  )
  if cl_footer_spans is None and not blank_non_prose and not has_frontmatter:
    return doc.source_text
  lines: list[str] = []
  for line_index, line in enumerate(doc.source_lines):
    zone = doc.zones[line_index]
    should_blank = (
        bool(zone & models.LineZone.FRONTMATTER)
        or (blank_non_prose and bool(zone & _VALE_BLANK_ZONES))
        or (
            cl_footer_spans is not None
            and cl_footer_spans.is_blank_line(
                line_index, line, zone, mask_blocks.FOOTER_TAG_RE
            )
        )
    )
    lines.append('' if should_blank else line)
  return '\n'.join(lines)


def parse_vale_json(
    raw_stdout: str, filename: str
) -> tuple[models.Finding, ...] | None:
  """Parses Vale `--output=JSON` stdout, or returns None on invalid JSON."""
  text = raw_stdout.strip()
  if not text:
    return ()
  try:
    payload = json.loads(text)
  except json.JSONDecodeError:
    return None
  if not isinstance(payload, dict):
    return None

  findings: list[models.Finding] = []
  for alerts in payload.values():
    if not isinstance(alerts, list):
      continue
    for alert in alerts:
      if not isinstance(alert, dict):
        continue
      span = alert.get('Span')
      column = (
          int(span[0])
          if isinstance(span, list) and span and isinstance(span[0], int)
          else 1
      )
      action = alert.get('Action')
      params = action.get('Params') if isinstance(action, dict) else None
      fix = (
          f"Consider '{params[0]}'."
          if isinstance(params, list) and params
          else ''
      )
      severity = _VALE_SEVERITY_MAP.get(
          str(alert.get('Severity', 'warning')).lower(), 'warning'
      )
      findings.append(
          models.Finding(
              file=filename,
              line=max(1, int(alert.get('Line', 1))),
              col=max(1, column),
              rule=str(alert.get('Check', 'vale')),
              severity=severity,
              backend='vale',
              match=str(alert.get('Match', '')),
              message=str(alert.get('Message', '')),
              fix=fix,
          )
      )
  return tuple(findings)


def _link_vocab_entry(
    dest_root: str, name: str, source_dir: str, linked_names: list[str]
) -> None:
  if name in linked_names or not os.path.isdir(source_dir):
    return
  os.makedirs(dest_root, exist_ok=True)
  os.symlink(os.path.realpath(source_dir), os.path.join(dest_root, name))
  linked_names.append(name)


def _link_vocab_subdirs(
    dest_root: str, parent_dir: str, linked_names: list[str]
) -> None:
  for entry in sorted(os.listdir(parent_dir)):
    _link_vocab_entry(
        dest_root, entry, os.path.join(parent_dir, entry), linked_names
    )


def _link_vocab_dirs(
    dest_root: str, base_styles_dir: str, overlay_dir: str | None
) -> tuple[str, ...]:
  """Symlinks available Vale vocabularies and returns active vocab names."""
  linked_names: list[str] = []
  for vocab_name, vocab_dir in config_loader.discover_overlay_vocab_dirs(
      overlay_dir
  ):
    _link_vocab_entry(dest_root, vocab_name, vocab_dir, linked_names)

  base_vocab = os.path.join(
      os.path.dirname(base_styles_dir), 'config', 'vocabularies'
  )
  if os.path.isdir(base_vocab):
    _link_vocab_subdirs(dest_root, base_vocab, linked_names)
  return tuple(linked_names)


def _stage_glossary_vocab(
    dest_root: str,
    glossary_terms: Sequence[str],
    existing_names: Sequence[str],
) -> str | None:
  """Writes an ephemeral Vale vocabulary `accept.txt` for `glossary_terms`.

  Args:
    dest_root: Temporary `config/vocabularies` directory inside the Vale stage.
    glossary_terms: Raw user and CLI glossary terms to escape into `accept.txt`.
    existing_names: Already-linked vocabulary directory names to avoid colliding
      with.

  Returns:
    Staged vocabulary directory name (choosing the first unused name starting
    from `'glossary'`, then `'lint_prose_glossary'`, then numbered suffixes so
    symlinked caller vocabularies are never overwritten), or `None` when
    `glossary_terms` contains no non-empty terms.
  """
  escaped_lines = sorted({
      _VALE_REGEX_META_RE.sub(r'\\\1', term) for term in glossary_terms if term
  })
  if not escaped_lines:
    return None
  used_names = set(existing_names)
  vocab_name = 'glossary'
  if vocab_name in used_names:
    vocab_name = 'lint_prose_glossary'
    suffix = 2
    while vocab_name in used_names:
      vocab_name = f'lint_prose_glossary_{suffix}'
      suffix += 1
  vocab_dir = os.path.join(dest_root, vocab_name)
  os.makedirs(vocab_dir, exist_ok=False)
  with open(
      os.path.join(vocab_dir, 'accept.txt'), 'w', encoding='utf-8'
  ) as accept_file:
    accept_file.write('\n'.join(escaped_lines) + '\n')
  return vocab_name


@contextlib.contextmanager
def stage_vale_workspace(
    *,
    base_dir: str,
    overlay_dir: str | None,
    disabled_rules: Sequence[str],
    glossary_terms: Sequence[str] = (),
    vale_bin: str | None = None,
    fallback_bin_names: Sequence[str] = (),
) -> Iterator[ValeSession | models.BackendSkipReason]:
  """Stages one ephemeral `.vale.ini` and style symlink tree for a batch.

  Args:
    base_dir: Base package directory used to locate `cashpw` Vale styles.
    overlay_dir: Optional overlay directory for extra `work` styles and
      vocabularies, or None to use only base styles.
    disabled_rules: Vale rule names disabled in the generated `.vale.ini`.
    glossary_terms: Optional extra glossary terms written to an ephemeral Vale
      vocabulary `accept.txt`.
    vale_bin: Explicit Vale binary path, or None to auto-discover via
      `resolve_vale_binary`.
    fallback_bin_names: Optional ordered executable names searched after
      `'vale'` when `vale_bin` and `LINT_PROSE_VALE_BIN` are unset.

  Returns:
    A `ValeSession` when Vale and base styles are available, or a
    `models.BackendSkipReason` (`'binary_not_found'` or `'styles_not_found'`)
    when staging is skipped.
  """
  resolved_bin = resolve_vale_binary(
      vale_bin, fallback_names=fallback_bin_names
  )
  if resolved_bin is None:
    yield 'binary_not_found'
    return

  base_styles = resolve_base_styles_dir(base_dir)
  if base_styles is None:
    yield 'styles_not_found'
    return

  with tempfile.TemporaryDirectory(prefix='lint_prose_vale_') as tmp_dir:
    styles_dir = os.path.join(tmp_dir, 'styles')
    os.makedirs(styles_dir)
    os.symlink(base_styles, os.path.join(styles_dir, 'cashpw'))
    enabled_styles = ['cashpw']
    if overlay_dir is not None:
      work_styles = os.path.join(overlay_dir, 'vale_styles', 'work')
      if os.path.isdir(work_styles):
        os.symlink(
            os.path.realpath(work_styles), os.path.join(styles_dir, 'work')
        )
        enabled_styles.append('work')

    vocab_root = os.path.join(styles_dir, 'config', 'vocabularies')
    vocab_names = list(_link_vocab_dirs(vocab_root, base_styles, overlay_dir))
    if glossary_vocab := _stage_glossary_vocab(
        vocab_root, glossary_terms, vocab_names
    ):
      vocab_names.append(glossary_vocab)
    ini_path = os.path.join(tmp_dir, '.vale.ini')
    with open(ini_path, 'w', encoding='utf-8') as ini_file:
      ini_file.write(
          render_vale_ini(enabled_styles, vocab_names, disabled_rules)
      )
    yield ValeSession(resolved_bin, ini_path, build_vale_env())


def run_vale_with_session(
    session: ValeSession,
    *,
    text: str,
    filename: str,
    extension: str,
    timeout_s: float = models.DEFAULT_VALE_TIMEOUT_S,
) -> models.BackendRunOutcome:
  """Executes Vale against `text` using a pre-staged `ValeSession`."""
  cmd = [
      session.vale_bin,
      f'--config={session.ini_path}',
      '--no-global',
      '--no-exit',
      f'--ext={extension}',
      '--output=JSON',
  ]
  try:
    proc = subprocess.run(
        cmd,
        input=text,
        text=True,
        capture_output=True,
        env=dict(session.env),
        timeout=timeout_s,
        check=False,
    )
  except subprocess.TimeoutExpired as err:
    return models.BackendRunOutcome(skip_reason='timeout', detail=str(err))
  except OSError as err:
    return models.BackendRunOutcome(
        skip_reason='execution_error', detail=str(err)
    )

  stderr_text = proc.stderr.strip() if proc.stderr else ''
  if proc.returncode != 0:
    return models.BackendRunOutcome(
        skip_reason='execution_error',
        detail=stderr_text or f'exit code {proc.returncode}',
    )
  parsed = parse_vale_json(proc.stdout, filename)
  if parsed is None:
    return models.BackendRunOutcome(
        skip_reason='invalid_json',
        detail=stderr_text or 'invalid JSON output from vale',
    )
  return models.BackendRunOutcome(findings=parsed, detail=stderr_text)
