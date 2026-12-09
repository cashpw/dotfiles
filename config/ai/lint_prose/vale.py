"""Isolated Vale backend planning, workspace staging, and JSON parsing."""

from collections.abc import Iterator, Mapping, Sequence
import contextlib
import dataclasses
import json
import os
import shutil
import subprocess
import tempfile
import types

from . import models

# Paired with `--no-global` so host `~/.vale.ini` or exported env vars cannot
# inject unrequested styles into deterministic ephemeral Vale invocations.
_VALE_ENV_STRIP: frozenset[str] = frozenset(
    {'VALE_CONFIG_PATH', 'VALE_STYLES_PATH'}
)
_VALE_SEVERITY_MAP: Mapping[str, models.Severity] = types.MappingProxyType(
    {'error': 'error', 'warning': 'warning', 'suggestion': 'info'}
)


@dataclasses.dataclass(frozen=True, slots=True)
class ValeSession:
  """Staged ephemeral Vale configuration reusable across a batch of files.

  Attributes:
    vale_bin: Resolved path to the executable `vale` binary.
    ini_path: Path to the ephemeral `.vale.ini` configuration file.
    env: Sanitized environment mapping stripped of Vale override variables.
  """

  vale_bin: str
  ini_path: str
  env: Mapping[str, str]


def _is_executable_file(path: str) -> bool:
  return os.path.isfile(path) and os.access(path, os.X_OK)


def resolve_vale_binary(vale_bin: str | None = None) -> str | None:
  """Resolves an executable `vale` binary path.

  Args:
    vale_bin: Explicit binary path override, or None to search `PATH` and
      `~/.local/bin/vale`.

  Returns:
    Executable path string, or None if no executable Vale binary was found.
  """
  if vale_bin is not None:
    return vale_bin if _is_executable_file(vale_bin) else None
  found = shutil.which('vale')
  if found:
    return found
  fallback = os.path.expanduser(os.path.join('~', '.local', 'bin', 'vale'))
  return fallback if _is_executable_file(fallback) else None


def resolve_base_styles_dir(base_dir: str) -> str | None:
  """Resolves the `cashpw` Vale styles directory.

  Args:
    base_dir: Base directory containing `profiles.json`.

  Returns:
    Real path to the `cashpw` styles directory, or None if not found.
  """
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
) -> dict[str, str]:
  """Returns a copy of `base_env` stripped of host Vale override variables.

  Args:
    base_env: Source environment mapping, or None to read `os.environ`.

  Returns:
    Environment dictionary safe to pass to `subprocess.run`.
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
  """Renders a deterministic `.vale.ini` configuration string.

  Args:
    enabled_styles: Ordered Vale style directory names to enable.
    vocab_names: Ordered Vale vocabulary names to activate.
    disabled_rules: Deduplicated Vale rule names to disable with `= NO`.

  Returns:
    Complete `.vale.ini` file content ending with a trailing newline.
  """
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


def parse_vale_json(
    raw_stdout: str,
    filename: str,
) -> tuple[models.Finding, ...] | None:
  """Parses Vale `--output=JSON` stdout into normalized `Finding` objects.

  Args:
    raw_stdout: Standard output captured from Vale.
    filename: Logical filename to attach to each finding.

  Returns:
    Tuple of normalized findings (empty tuple for blank stdout), or None if
    `raw_stdout` is not a valid JSON object.
  """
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
    dest_root: str,
    name: str,
    source_dir: str,
    linked_names: list[str],
) -> None:
  if name in linked_names or not os.path.isdir(source_dir):
    return
  os.makedirs(dest_root, exist_ok=True)
  os.symlink(os.path.realpath(source_dir), os.path.join(dest_root, name))
  linked_names.append(name)


def _link_vocab_subdirs(
    dest_root: str,
    parent_dir: str,
    linked_names: list[str],
) -> None:
  for entry in sorted(os.listdir(parent_dir)):
    _link_vocab_entry(
        dest_root, entry, os.path.join(parent_dir, entry), linked_names
    )


def _link_vocab_dirs(
    dest_root: str,
    base_styles_dir: str,
    overlay_dir: str | None,
) -> tuple[str, ...]:
  """Symlinks available Vale vocabularies and returns active vocab names."""
  linked_names: list[str] = []
  if overlay_dir is not None:
    for dirname in ('vocab', 'Vocab'):
      candidate = os.path.join(overlay_dir, 'vale_styles', dirname)
      if not os.path.isdir(candidate):
        continue
      has_flat_vocab = os.path.isfile(
          os.path.join(candidate, 'accept.txt')
      ) or os.path.isfile(os.path.join(candidate, 'reject.txt'))
      if has_flat_vocab:
        _link_vocab_entry(dest_root, 'work', candidate, linked_names)
      _link_vocab_subdirs(dest_root, candidate, linked_names)

  base_vocab = os.path.join(
      os.path.dirname(base_styles_dir), 'config', 'vocabularies'
  )
  if os.path.isdir(base_vocab):
    _link_vocab_subdirs(dest_root, base_vocab, linked_names)
  return tuple(linked_names)


@contextlib.contextmanager
def stage_vale_workspace(
    *,
    base_dir: str,
    overlay_dir: str | None,
    disabled_rules: Sequence[str],
    vale_bin: str | None = None,
) -> Iterator[tuple[ValeSession | None, str | None]]:
  """Stages one ephemeral `.vale.ini` and style symlink tree for a batch.

  Args:
    base_dir: Base directory containing `profiles.json` and `vale_styles/`.
    overlay_dir: Resolved overlay directory path, or None.
    disabled_rules: Deduplicated Vale rule IDs disabled for the profile.
    vale_bin: Optional explicit Vale binary path, or None to auto-discover.

  Returns:
    Context manager yielding `(ValeSession, None)` on success, or
    `(None, skip_reason)` when the binary or styles cannot be resolved.
  """
  resolved_bin = resolve_vale_binary(vale_bin)
  if resolved_bin is None:
    yield (None, 'binary_not_found')
    return

  base_styles = resolve_base_styles_dir(base_dir)
  if base_styles is None:
    yield (None, 'styles_not_found')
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

    vocab_names = _link_vocab_dirs(
        os.path.join(styles_dir, 'config', 'vocabularies'),
        base_styles,
        overlay_dir,
    )
    ini_path = os.path.join(tmp_dir, '.vale.ini')
    with open(ini_path, 'w', encoding='utf-8') as ini_file:
      ini_file.write(
          render_vale_ini(enabled_styles, vocab_names, disabled_rules)
      )
    session = ValeSession(
        vale_bin=resolved_bin,
        ini_path=ini_path,
        env=build_vale_env(),
    )
    yield (session, None)


def run_vale_with_session(
    session: ValeSession,
    *,
    text: str,
    filename: str,
    extension: str,
    timeout_s: float = models.DEFAULT_VALE_TIMEOUT_S,
) -> models.ValeRunOutcome:
  """Executes Vale against `text` using a pre-staged `ValeSession`.

  Args:
    session: Staged ephemeral Vale session.
    text: Prepared document text to pass to Vale stdin.
    filename: Logical filename attached to findings.
    extension: Vale syntax extension (for example, `'.md'` or `'.org'`).
    timeout_s: Subprocess timeout in seconds.

  Returns:
    `ValeRunOutcome` containing normalized findings or skip/error diagnostics.
  """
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
    return models.ValeRunOutcome(skip_reason='timeout', detail=str(err))
  except OSError as err:
    return models.ValeRunOutcome(skip_reason='execution_error', detail=str(err))

  stderr_text = proc.stderr.strip() if proc.stderr else ''
  if proc.returncode != 0:
    return models.ValeRunOutcome(
        skip_reason='execution_error',
        detail=stderr_text or f'exit code {proc.returncode}',
    )
  parsed = parse_vale_json(proc.stdout, filename)
  if parsed is None:
    return models.ValeRunOutcome(
        skip_reason='execution_error',
        detail=stderr_text or 'invalid JSON output from vale',
    )
  return models.ValeRunOutcome(
      findings=parsed,
      skip_reason=None,
      detail=stderr_text,
  )


def run_vale(
    *,
    text: str,
    filename: str,
    extension: str,
    base_dir: str,
    overlay_dir: str | None,
    disabled_rules: Sequence[str],
    vale_bin: str | None = None,
    timeout_s: float = models.DEFAULT_VALE_TIMEOUT_S,
) -> models.ValeRunOutcome:
  """Runs Vale once in an isolated ephemeral directory and returns the outcome.

  Args:
    text: Prepared document text passed to Vale stdin.
    filename: Logical filename attached to findings.
    extension: Vale syntax extension (`'.md'` or `'.org'`).
    base_dir: Base directory containing `profiles.json`.
    overlay_dir: Resolved overlay directory path, or None.
    disabled_rules: Deduplicated Vale rule IDs disabled for the profile.
    vale_bin: Optional explicit Vale binary path, or None to auto-discover.
    timeout_s: Subprocess timeout in seconds.

  Returns:
    `ValeRunOutcome` containing normalized findings or skip/error diagnostics.
  """
  with stage_vale_workspace(
      base_dir=base_dir,
      overlay_dir=overlay_dir,
      disabled_rules=disabled_rules,
      vale_bin=vale_bin,
  ) as (session, skip_reason):
    if session is None:
      return models.ValeRunOutcome(skip_reason=skip_reason)
    return run_vale_with_session(
        session,
        text=text,
        filename=filename,
        extension=extension,
        timeout_s=timeout_s,
    )
