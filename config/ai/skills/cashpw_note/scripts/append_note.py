#!/usr/bin/env python3
"""Appends one validated self-improvement note to the local JSONL inbox.

Runs directly under `python3 -S -B` with stdlib-only imports (no `absl`) so
`/cashpw-note` works without Blaze from both CitC and read-only head paths.
"""

from collections.abc import Mapping, Sequence
import dataclasses
import json
import os
import re
import stat
import sys
import time

SCHEMA_VERSION = 1
NOTE_SOURCE = 'cashpw_note'
NOTES_FILENAME = 'notes.jsonl'
DEFAULT_STATE_DIR = os.path.join(
    '~', '.local', 'state', 'jetski', 'self-improve'
)
ALLOWED_KINDS: frozenset[str] = frozenset({
    'cli_example',
    'guidance',
    'tone',
    'rewrite_or_prune',
    'missing_skill',
    'central_skill_gap',
})
MAX_TARGET_CHARS = 120
MAX_NOTE_CHARS = 800
MAX_SESSION_ID_CHARS = 128
MAX_NOTES_BYTES = 2 * 1024 * 1024

_KNOWN_PLACEHOLDER_RE = re.compile(
    r'(?:<|\{)\s*(?:session_id|session-id|kind|target|note)\s*(?:>|\})',
    re.IGNORECASE,
)
_PLACEHOLDER_TOKEN_RE = re.compile(
    r'(?:<[A-Za-z_][A-Za-z0-9_ .-]*>|\{[A-Za-z_][A-Za-z0-9_ .-]*\})'
)
_VALUE_FLAGS: frozenset[str] = frozenset({
    '--kind',
    '--target',
    '--session-id',
    '--note',
    '--state-dir',
})

_USAGE = (
    'Usage: append_note.py --kind <kind> --target <target>'
    ' (--note <text> | --note-stdin)'
    ' [--session-id <id>] [--state-dir <dir>]\n'
)


@dataclasses.dataclass(frozen=True)
class _CliArgs:
  """Parsed command-line arguments for `append_note.py`.

  Attributes:
    kind: Note category name.
    target: Skill, rule, prompt, or CLI target name.
    session_id: Optional Jetski conversation ID.
    note: Inline note text, or `None` when reading from stdin.
    note_stdin: Whether to read the note text from stdin.
    state_dir: Directory containing `notes.jsonl`.
  """

  kind: str
  target: str
  session_id: str
  note: str | None
  note_stdin: bool
  state_dir: str


def _reject_placeholder(
    field_name: str,
    value: str,
    *,
    allow_embedded_tokens: bool,
) -> None:
  """Raises `ValueError` if `value` contains an unsubstituted placeholder."""
  token_match = (
      _PLACEHOLDER_TOKEN_RE.fullmatch(value)
      if allow_embedded_tokens
      else _PLACEHOLDER_TOKEN_RE.search(value)
  )
  if _KNOWN_PLACEHOLDER_RE.search(value) or token_match:
    raise ValueError(
        f'{field_name} contains an unsubstituted placeholder: {value!r}'
    )


def build_note_record(
    *,
    kind: str,
    target: str,
    note: str,
    session_id: str = '',
    now_epoch: float | None = None,
) -> Mapping[str, object]:
  """Validates note fields and returns one schema-v1 JSONL record mapping.

  Args:
    kind: Note kind from `ALLOWED_KINDS`.
    target: Target skill, rule, prompt, or CLI name (`1..120` chars).
    note: Concrete observed improvement note (`1..800` chars).
    session_id: Optional conversation ID (`<= 128` chars).
    now_epoch: Optional UTC epoch override for deterministic timestamps; `None`
      uses the current wall clock.

  Returns:
    Mapping ready for JSON serialization into `notes.jsonl`.

  Raises:
    ValueError: If any field is missing, out of bounds, invalid, or contains an
      unsubstituted placeholder token.
  """
  kind_clean = kind.strip()
  _reject_placeholder('kind', kind_clean, allow_embedded_tokens=False)
  if kind_clean not in ALLOWED_KINDS:
    allowed = ', '.join(sorted(ALLOWED_KINDS))
    raise ValueError(f'Invalid kind {kind_clean!r}; expected one of: {allowed}')

  target_clean = target.strip()
  if not target_clean:
    raise ValueError('target must be non-empty.')
  _reject_placeholder('target', target_clean, allow_embedded_tokens=False)
  if len(target_clean) > MAX_TARGET_CHARS:
    raise ValueError(
        f'target exceeds {MAX_TARGET_CHARS} chars (got {len(target_clean)}).'
    )

  note_clean = note.strip()
  if not note_clean:
    raise ValueError('note must be non-empty.')
  _reject_placeholder('note', note_clean, allow_embedded_tokens=True)
  if len(note_clean) > MAX_NOTE_CHARS:
    raise ValueError(
        f'note exceeds {MAX_NOTE_CHARS} chars (got {len(note_clean)}).'
    )

  session_id_clean = session_id.strip()
  if session_id_clean:
    _reject_placeholder(
        'session_id', session_id_clean, allow_embedded_tokens=False
    )
    if len(session_id_clean) > MAX_SESSION_ID_CHARS:
      raise ValueError(
          f'session_id exceeds {MAX_SESSION_ID_CHARS} chars '
          f'(got {len(session_id_clean)}).'
      )

  ts = time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime(now_epoch))
  return {
      'schema_version': SCHEMA_VERSION,
      'ts': ts,
      'source': NOTE_SOURCE,
      'session_id': session_id_clean,
      'kind': kind_clean,
      'target': target_clean,
      'note': note_clean,
  }


def _write_all(fd: int, data: bytes) -> None:
  """Writes all bytes in `data` to file descriptor `fd`."""
  view = memoryview(data)
  written = 0
  while written < len(view):
    count = os.write(fd, view[written:])
    if count <= 0:
      raise OSError('short write to notes file')
    written += count


def _check_regular_file(dir_fd: int, filename: str) -> os.stat_result | None:
  """Returns lstat info if `filename` exists and is a regular non-symlink file.

  Args:
    dir_fd: Open directory file descriptor.
    filename: Basename inside `dir_fd`.

  Returns:
    The `os.stat_result` for `filename`, or `None` if `filename` does not exist.

  Raises:
    OSError: If `filename` is a symlink or non-regular file.
  """
  try:
    st = os.lstat(filename, dir_fd=dir_fd)
  except FileNotFoundError:
    return None
  if stat.S_ISLNK(st.st_mode) or not stat.S_ISREG(st.st_mode):
    raise OSError(f'Refusing to touch non-regular or symlinked {filename}.')
  return st


def append_note(
    *,
    kind: str,
    target: str,
    note: str,
    session_id: str = '',
    state_dir: str | os.PathLike[str] = DEFAULT_STATE_DIR,
    max_bytes: int = MAX_NOTES_BYTES,
    now_epoch: float | None = None,
) -> Mapping[str, object]:
  """Validates and safely appends one note record to `<state_dir>/notes.jsonl`.

  Enforces `0700` on `state_dir`, `0600` on `notes.jsonl`, rejects symlinks on
  `state_dir`, `notes.jsonl`, and `notes.jsonl.1`, rotates `notes.jsonl` to
  `notes.jsonl.1` once it reaches `max_bytes`, and writes the JSONL line via a
  full-write loop.

  Args:
    kind: Note kind from `ALLOWED_KINDS`.
    target: Target skill, rule, prompt, or CLI name.
    note: Concrete observed improvement note.
    session_id: Optional conversation ID.
    state_dir: Inbox directory path (defaults to `DEFAULT_STATE_DIR`).
    max_bytes: Rotation threshold in bytes (defaults to 2 MiB).
    now_epoch: Optional UTC epoch override; `None` uses the current wall clock.

  Returns:
    The validated record mapping that was appended.

  Raises:
    ValueError: If validation fails or `state_dir` is empty.
    OSError: If directory/file safety checks or I/O fail.
  """
  record = build_note_record(
      kind=kind,
      target=target,
      note=note,
      session_id=session_id,
      now_epoch=now_epoch,
  )
  raw_state_dir = os.fspath(state_dir).strip()
  if not raw_state_dir:
    raise ValueError('state_dir must be non-empty.')
  abs_dir = os.path.abspath(os.path.expanduser(raw_state_dir))

  try:
    dir_st = os.lstat(abs_dir)
  except FileNotFoundError:
    os.makedirs(abs_dir, mode=0o700, exist_ok=True)
    dir_st = os.lstat(abs_dir)

  if stat.S_ISLNK(dir_st.st_mode) or not stat.S_ISDIR(dir_st.st_mode):
    raise OSError(f'State directory must be a non-symlink directory: {abs_dir}')

  dir_fd = os.open(abs_dir, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
  try:
    os.fchmod(dir_fd, 0o700)
    file_st = _check_regular_file(dir_fd, NOTES_FILENAME)
    if file_st is not None and max_bytes > 0 and file_st.st_size >= max_bytes:
      backup_name = f'{NOTES_FILENAME}.1'
      _check_regular_file(dir_fd, backup_name)
      os.replace(
          NOTES_FILENAME, backup_name, src_dir_fd=dir_fd, dst_dir_fd=dir_fd
      )

    line = (json.dumps(record, separators=(',', ':')) + '\n').encode('utf-8')
    fd = os.open(
        NOTES_FILENAME,
        os.O_WRONLY | os.O_CREAT | os.O_APPEND | os.O_NOFOLLOW,
        0o600,
        dir_fd=dir_fd,
    )
    try:
      fd_st = os.fstat(fd)
      if not stat.S_ISREG(fd_st.st_mode):
        raise OSError(f'Refusing to write non-regular file: {NOTES_FILENAME}')
      os.fchmod(fd, 0o600)
      _write_all(fd, line)
    finally:
      os.close(fd)
  finally:
    os.close(dir_fd)

  return record


def _parse_args(argv: Sequence[str]) -> _CliArgs | None:
  """Parses CLI flags, returning `None` on `--help` or raising `ValueError`."""
  values: dict[str, str] = {}
  note_stdin = False
  idx = 0
  while idx < len(argv):
    arg = argv[idx]
    if arg in ('-h', '--help'):
      return None
    if arg == '--note-stdin':
      note_stdin = True
      idx += 1
      continue

    flag_name = arg
    flag_val: str | None = None
    if '=' in arg and arg.startswith('--'):
      flag_name, flag_val = arg.split('=', 1)
    if flag_name in _VALUE_FLAGS:
      if flag_val is None:
        if idx + 1 >= len(argv):
          raise ValueError(f'Missing value for {flag_name}.')
        idx += 1
        flag_val = argv[idx]
      values[flag_name] = flag_val
      idx += 1
      continue

    raise ValueError(f'Unknown argument: {arg}')

  if '--kind' not in values:
    raise ValueError('--kind is required.')
  if '--target' not in values:
    raise ValueError('--target is required.')
  note = values.get('--note')
  if note_stdin and note is not None:
    raise ValueError('--note and --note-stdin are mutually exclusive.')
  if not note_stdin and note is None:
    raise ValueError('One of --note or --note-stdin is required.')

  return _CliArgs(
      kind=values['--kind'],
      target=values['--target'],
      session_id=values.get('--session-id', ''),
      note=note,
      note_stdin=note_stdin,
      state_dir=values.get('--state-dir', DEFAULT_STATE_DIR),
  )


def run_cli(
    argv: Sequence[str],
    *,
    stdin_text: str | None = None,
) -> tuple[int, str, str]:
  """Executes the CLI and returns `(exit_code, stdout, stderr)`.

  Args:
    argv: Command-line arguments excluding `argv[0]`.
    stdin_text: Optional stdin string override for testing; `None` reads
      `sys.stdin` when `--note-stdin` is passed.

  Returns:
    Tuple `(exit_code, stdout, stderr)`.
  """
  try:
    parsed = _parse_args(argv)
  except ValueError as err:
    return 2, '', f'append_note: {err}\n'
  if parsed is None:
    return 0, _USAGE, ''

  note_text = (
      (stdin_text if stdin_text is not None else sys.stdin.read())
      if parsed.note_stdin
      else (parsed.note or '')
  )
  try:
    record = append_note(
        kind=parsed.kind,
        target=parsed.target,
        note=note_text,
        session_id=parsed.session_id,
        state_dir=parsed.state_dir,
    )
  except (ValueError, OSError) as err:
    return 1, '', f'append_note: {err}\n'

  return 0, f"Saved {record['kind']} note for {record['target']}.\n", ''


def main() -> None:
  """Entry point for direct `python3 -S -B` invocation."""
  code, stdout_text, stderr_text = run_cli(sys.argv[1:])
  if stdout_text:
    sys.stdout.write(stdout_text)
    sys.stdout.flush()
  if stderr_text:
    sys.stderr.write(stderr_text)
    sys.stderr.flush()
  raise SystemExit(code)


if __name__ == '__main__':
  main()
