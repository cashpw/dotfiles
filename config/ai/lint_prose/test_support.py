"""Hermetic pure-stdlib test helpers for the `lint_prose` package."""

from collections.abc import Mapping, Sequence
import contextlib
import copy
import dataclasses
import functools
import io
import json
import os
import sys
import tempfile
from typing import Literal
import unittest
from unittest import mock

from . import config as config_loader
from . import lint_prose
from . import models

_MANIFEST_VERSION = '1'
_MANIFEST_BACKENDS: tuple[str, ...] = ('structural', 'vale', 'harper')
_MANIFEST_BOOL_KEYS: tuple[str, ...] = (
    'strict',
    'require_footers',
    'style_as_info',
    'expect_ok_structural',
    'expect_ok_vale',
    'expect_ok_harper',
)
_MANIFEST_SEVERITIES: frozenset[str] = frozenset({'error', 'warning', 'info'})
_VALID_MANIFEST_KEYS: frozenset[str] = frozenset({'version', 'cases'})
_REQUIRED_MANIFEST_CASE_KEYS: frozenset[str] = frozenset({'id', 'file'})
_VALID_MANIFEST_CASE_KEYS: frozenset[str] = frozenset({
    'id',
    'file',
    'profile',
    'syntax',
    'strict',
    'require_footers',
    'style_as_info',
    'disabled_rules',
    'glossary',
    'description',
    'notes',
    'expect_ok_structural',
    'structural_must_flag',
    'structural_must_not_flag',
    'structural_must_not_flag_lines',
    'expect_ok_vale',
    'vale_must_flag',
    'vale_must_not_flag',
    'vale_must_not_flag_lines',
    'expect_ok_harper',
    'harper_must_flag',
    'harper_must_not_flag',
    'harper_must_not_flag_lines',
})
_VALID_MANIFEST_REQ_KEYS: frozenset[str] = frozenset({
    'rule',
    'match_contains',
    'line',
    'severity',
})
_ISOLATED_ENV_VARS: frozenset[str] = frozenset(
    {'LINT_PROSE_OVERLAY_DIR', 'LINT_PROSE_GLOSSARY_PATH'}
)


@functools.lru_cache(maxsize=1)
def _read_base_profiles_json() -> Mapping[str, object]:
  profiles_path = os.path.join(
      config_loader.resolve_base_dir(), 'profiles.json'
  )
  with open(profiles_path, encoding='utf-8') as file_obj:
    data = json.load(file_obj)
  if not isinstance(data, dict):
    raise ValueError(f'Expected JSON object in {profiles_path}')
  return data


def load_base_data() -> dict[str, object]:
  """Returns a fresh mutable deep copy of base `profiles.json` data."""
  return dict(copy.deepcopy(_read_base_profiles_json()))


@functools.lru_cache(maxsize=1)
def base_config() -> models.CompiledConfig:
  """Returns a cached frozen personal config without any overlay."""
  return config_loader.parse_config(
      _read_base_profiles_json(),
      overlay_data=None,
      base_dir=config_loader.resolve_base_dir(),
      overlay_dir=None,
  )


def synthetic_overlay_data() -> dict[str, object]:
  """Returns a fresh overlay payload exercising structural and safety fields."""
  return {
      'footer_ignore_prefixes': ['TRAILER:'],
      'required_final_footer_tags': ['TAG=ok'],
      'backticked_prose_patterns': [
          {
              'pattern': r'staging|ref/\d+',
              'message': 'Write environments and short refs unbackticked.',
              'severity': 'warning',
              'profiles': ['human-doc', 'bug', 'cl-desc'],
          },
      ],
      'shortlink_collision_prefixes': ['short/', 'docs/'],
      'shortlink_collision_profiles': ['bug'],
      'dismissive_triage_patterns': [
          {
              'pattern': r'(?<!non-)\btrivial\b',
              'message': 'Describe bugs neutrally without "trivial".',
          },
      ],
      'safety_patterns': [
          {
              'rule': 'internal-spec-leak',
              'pattern': r'internal-spec\.md',
              'severity': 'error',
              'non_overridable': True,
              'profile_overrides': {
                  'bug': {
                      'scope': 'above_details',
                      'message': 'Do not link internal-spec.md above fold.',
                      'fix': 'Move the link inside <details>.',
                  },
                  'human-doc': {
                      'scope': 'non_for_agents',
                      'message': 'Keep internal-spec.md under For agents.',
                      'fix': 'Move the link under For agents.',
                  },
                  'cl-desc': {
                      'scope': 'raw_and_urls',
                      'message': (
                          'Keep internal-spec.md out of CL descriptions.'
                      ),
                      'fix': 'Remove the link.',
                  },
              },
          },
      ],
  }


def compile_test_config(overlay: Mapping[str, object]) -> models.CompiledConfig:
  """Compiles base `profiles.json` merged with an explicit overlay mapping."""
  return config_loader.parse_config(
      _read_base_profiles_json(),
      overlay,
      base_dir=config_loader.resolve_base_dir(),
      overlay_dir=None,
  )


@functools.lru_cache(maxsize=1)
def synthetic_overlay_config() -> models.CompiledConfig:
  """Returns a cached frozen config compiled with `synthetic_overlay_data`."""
  return compile_test_config(synthetic_overlay_data())


def _reject_empty_overlay_dir(overlay_dir: str | None) -> None:
  """Raises when `overlay_dir` is empty (which auto-discovers host state)."""
  if overlay_dir is not None and not overlay_dir:
    raise ValueError(
        'overlay_dir must be a non-empty path or None; an empty string falls'
        ' through to host overlay auto-discovery.'
    )


def isolated_env(
    base_env: Mapping[str, str] | None = None,
    *,
    home: str | None = None,
) -> dict[str, str]:
  """Returns a copy of an environment without host `lint_prose` state.

  Args:
    base_env: Environment mapping to copy, or None to copy `os.environ`.
    home: Replacement `HOME` directory so `~/.config/lint_prose/` and Harper
      user dictionaries cannot leak in, or None to keep the inherited `HOME`.

  Returns:
    Fresh mutable environment dict without `LINT_PROSE_OVERLAY_DIR` and
    `LINT_PROSE_GLOSSARY_PATH`, with `HOME` replaced when `home` is set.
  """
  source = os.environ if base_env is None else base_env
  env = {
      key: value
      for key, value in source.items()
      if key not in _ISOLATED_ENV_VARS
  }
  if home is not None:
    env['HOME'] = home
  return env


def lint_structural(
    text: str,
    *,
    filename: str = '<stdin>',
    profile: str = 'human-doc',
    syntax: str = 'auto',
    strict: bool = False,
    safety_only: bool = False,
    require_footers: bool = True,
    style_as_info: bool = False,
    baseline: int | None = None,
    disabled_rules: Sequence[str] = (),
    glossary: Sequence[str] = (),
    include_stats: bool = False,
    config: models.CompiledConfig | None = None,
    overlay: Mapping[str, object] | None = None,
    overlay_dir: str | None = None,
) -> models.LintResult:
  """Runs structural-only linting with Vale, Harper, and host state disabled.

  Args:
    text: Source document content to lint.
    filename: Logical filename for syntax auto-detection and diagnostics.
    profile: Profile name defined in the resolved configuration.
    syntax: Syntax parser (`'auto'`, `'markdown'`, `'org'`, `'email'`, or
      `'commit'`).
    strict: When True, warnings also fail `LintResult.ok`.
    safety_only: When True, runs only non-overridable safety checks.
    require_footers: When False, skips required footer tag checks on `cl-desc`.
    style_as_info: When True, downgrades advisory findings to `'info'`.
    baseline: Maximum allowed overridable failing findings, or None to disable
      the baseline so every failing finding fails `LintResult.ok`.
    disabled_rules: Rule IDs (or comma-separated strings) to suppress.
    glossary: Inline glossary terms or file paths.
    include_stats: When True, populates `LintResult.stats`.
    config: Precompiled `CompiledConfig`, or None.
    overlay: Overlay mapping compiled against base profiles, or None.
    overlay_dir: Non-empty overlay directory path on disk, or None.

  Returns:
    Hermetic structural `LintResult` (defaults to `base_config()` when `config`,
    `overlay`, and `overlay_dir` are all None).

  Raises:
    ValueError: If more than one of `config`, `overlay`, or `overlay_dir` is
      supplied, or if `overlay_dir` is empty (which would fall through to host
      overlay auto-discovery).
  """
  if sum(arg is not None for arg in (config, overlay, overlay_dir)) > 1:
    raise ValueError('Specify at most one of config, overlay, or overlay_dir.')
  _reject_empty_overlay_dir(overlay_dir)
  if overlay is not None:
    resolved_config: models.CompiledConfig | None = compile_test_config(overlay)
    resolved_overlay_dir: str | None = None
  elif config is not None:
    resolved_config = config
    resolved_overlay_dir = None
  elif overlay_dir is not None:
    resolved_config = None
    resolved_overlay_dir = overlay_dir
  else:
    resolved_config = base_config()
    resolved_overlay_dir = None
  return lint_prose.lint_text(
      text,
      filename=filename,
      profile=profile,
      syntax=syntax,
      strict=strict,
      safety_only=safety_only,
      require_footers=require_footers,
      style_as_info=style_as_info,
      baseline=baseline,
      disabled_rules=disabled_rules,
      glossary=glossary,
      include_stats=include_stats,
      config=resolved_config,
      overlay_dir=resolved_overlay_dir,
      use_vale=False,
      use_harper=False,
      use_user_glossary=False,
  )


def format_findings(findings: Sequence[models.Finding]) -> str:
  """Formats findings into readable diagnostic lines for assertion messages."""
  if not findings:
    return '<no findings>'
  return '\n'.join(
      f'{finding.file}:{finding.line}:{finding.col} '
      f'{finding.severity.upper()} [{finding.rule}] match={finding.match!r}'
      for finding in findings
  )


def make_exec_stub(
    directory: str,
    name: str,
    body: str = '#!/bin/sh\nprintf "{}"\n',
) -> str:
  """Creates an executable POSIX `/bin/sh` stub script and returns its path."""
  path = os.path.join(directory, name)
  with open(path, 'w', encoding='utf-8') as file_obj:
    file_obj.write(body)
  os.chmod(path, 0o755)
  return path


@dataclasses.dataclass(frozen=True, slots=True)
class CliOutcome:
  """Captured streams and exit code from an in-process CLI invocation.

  Attributes:
    returncode: Integer exit status returned by `lint_prose.main`.
    stdout: Captured standard output text.
    stderr: Captured standard error text.
  """

  returncode: int
  stdout: str
  stderr: str

  def json(self) -> dict[str, object]:
    """Parses `stdout` as a JSON object."""
    payload = json.loads(self.stdout)
    if not isinstance(payload, dict):
      raise ValueError(f'Expected JSON object on stdout, got {payload!r}')
    return payload


def run_cli(
    argv: Sequence[str],
    *,
    stdin_text: str = '',
    isolate_env: bool = True,
) -> CliOutcome:
  """Runs `lint_prose.main` in-process with captured stdio streams.

  Args:
    argv: Command-line arguments passed to `lint_prose.main`.
    stdin_text: Text supplied on standard input.
    isolate_env: When True, strips `LINT_PROSE_OVERLAY_DIR` and
      `LINT_PROSE_GLOSSARY_PATH`, points `HOME` at an empty temporary directory,
      and prepends an empty `--overlay=<dir>` flag unless the options before any
      `--` separator already specify `--overlay`.

  Returns:
    Immutable `CliOutcome` with exit status and captured stdout/stderr.
  """
  effective_argv = list(argv)
  stdout = io.StringIO()
  stderr = io.StringIO()
  with contextlib.ExitStack() as stack:
    if isolate_env:
      option_args = (
          effective_argv[: effective_argv.index('--')]
          if '--' in effective_argv
          else effective_argv
      )
      has_overlay = any(
          arg == '--overlay' or arg.startswith('--overlay=')
          for arg in option_args
      )
      if not has_overlay:
        empty_overlay = stack.enter_context(tempfile.TemporaryDirectory())
        effective_argv = [f'--overlay={empty_overlay}', *effective_argv]
      isolated_home = stack.enter_context(tempfile.TemporaryDirectory())
      stack.enter_context(
          mock.patch.dict(
              os.environ, isolated_env(home=isolated_home), clear=True
          )
      )
    stack.enter_context(contextlib.redirect_stdout(stdout))
    stack.enter_context(contextlib.redirect_stderr(stderr))
    stack.enter_context(
        mock.patch.object(sys, 'stdin', io.StringIO(stdin_text))
    )
    returncode = lint_prose.main(effective_argv)
  return CliOutcome(
      returncode=returncode,
      stdout=stdout.getvalue(),
      stderr=stderr.getvalue(),
  )


def harper_lint(
    projected_text: str,
    substring: str,
    *,
    rule: str = 'SpellCheck',
    kind: str = 'Spelling',
    message: str = 'Mock Harper lint',
    suggestions: Sequence[str] = (),
    priority: int = 31,
    occurrence: int | None = None,
) -> dict[str, object]:
  """Builds a Harper JSON lint anchored to `substring` in `projected_text`.

  Args:
    projected_text: Exact Markdown string fed to Harper.
    substring: Non-empty substring to locate within `projected_text`.
    rule: Harper rule identifier (without `'harper.'` prefix).
    kind: Harper lint category string.
    message: Diagnostic message text.
    suggestions: Replacement suggestions emitted by Harper.
    priority: Numeric Harper lint priority.
    occurrence: Optional 0-based match index when `substring` appears multiple
      times, or None to require a unique occurrence.

  Returns:
    Harper JSON lint dictionary with exact 0-based `span` and 1-based `line` and
    `column`.

  Raises:
    ValueError: If `substring` is empty, missing, ambiguous when `occurrence` is
      None, or if `occurrence` is invalid or out of range.
  """
  if not substring:
    raise ValueError('substring must be non-empty.')
  if occurrence is None:
    char_start = projected_text.index(substring)
    if projected_text.find(substring, char_start + 1) != -1:
      raise ValueError(
          f'Substring {substring!r} appears multiple times in projected_text; '
          'pass a unique slice or explicit occurrence.'
      )
  else:
    if isinstance(occurrence, bool) or occurrence < 0:
      raise ValueError('occurrence must be a non-negative integer.')
    search_from = 0
    char_start = -1
    for _ in range(occurrence + 1):
      char_start = projected_text.index(substring, search_from)
      search_from = char_start + 1
  char_end = char_start + len(substring)
  prefix = projected_text[:char_start]
  line = prefix.count('\n') + 1
  column = char_start - prefix.rfind('\n')
  return {
      'rule': rule,
      'kind': kind,
      'line': line,
      'column': column,
      'matched_text': substring,
      'message': message,
      'priority': priority,
      'span': {'char_start': char_start, 'char_end': char_end},
      'suggestions': list(suggestions),
  }


def assert_corpus_expectations(
    test_case: unittest.TestCase,
    case_id: str,
    findings: Sequence[models.Finding],
    *,
    must_flag: Sequence[Mapping[str, object]],
    must_not_flag: Sequence[str],
    must_not_flag_lines: Sequence[int],
) -> None:
  """Verifies recall and precision assertions from a corpus manifest case.

  Args:
    test_case: Active `unittest.TestCase` used for assertions.
    case_id: Manifest case ID used to label failure messages.
    findings: Findings to check, already scoped to the backend under test.
    must_flag: Required findings. Each entry needs `'rule'` and may set
      `'match_contains'` (substring of `Finding.match`), `'line'` (1-based
      line), and `'severity'`; a finding satisfies the entry only when every
      supplied key matches.
    must_not_flag: Forbidden rule IDs, or `('*',)` to require zero findings.
    must_not_flag_lines: 1-based lines on which no finding may appear.
  """
  rendered = format_findings(findings)
  for req in must_flag:
    rule = str(req['rule'])
    match_sub = str(req.get('match_contains', ''))
    req_line = req.get('line')
    req_sev = req.get('severity')
    matched = any(
        finding.rule == rule
        and (not match_sub or match_sub in finding.match)
        and (req_line is None or finding.line == req_line)
        and (req_sev is None or finding.severity == req_sev)
        for finding in findings
    )
    test_case.assertTrue(
        matched,
        msg=f'{case_id}: missing expected finding {req!r};\n{rendered}',
    )

  if '*' in must_not_flag:
    test_case.assertEqual(
        tuple(findings),
        (),
        msg=f'{case_id}: expected zero findings;\n{rendered}',
    )
  else:
    forbidden = set(must_not_flag)
    for finding in findings:
      test_case.assertNotIn(
          finding.rule,
          forbidden,
          msg=f'{case_id}: unexpected forbidden rule {finding!r};\n{rendered}',
      )

  forbidden_lines = set(must_not_flag_lines)
  for finding in findings:
    test_case.assertNotIn(
        finding.line,
        forbidden_lines,
        msg=f'{case_id}: unexpected finding on masked line {finding!r}',
    )


def _assert_valid_line_no(
    test_case: unittest.TestCase,
    label: str,
    line_no: object,
    raw_lines: Sequence[str],
) -> None:
  """Asserts that `line_no` is an in-bounds 1-based non-blank line index."""
  test_case.assertIsInstance(line_no, int, msg=label)
  test_case.assertNotIsInstance(line_no, bool, msg=label)
  if not isinstance(line_no, int):
    return
  test_case.assertGreaterEqual(line_no, 1, msg=label)
  test_case.assertLessEqual(line_no, len(raw_lines), msg=label)
  test_case.assertTrue(
      raw_lines[line_no - 1].strip(),
      msg=f'{label} points to blank line {line_no}',
  )


def _require_sequence(raw: object, label: str) -> Sequence[object]:
  """Returns `raw` as a JSON list, rejecting strings and explicit nulls."""
  if not isinstance(raw, Sequence) or isinstance(raw, str):
    raise ValueError(f'{label}: expected list, got {raw!r}')
  return raw


def _require_str_tuple(raw: object, label: str) -> tuple[str, ...]:
  """Returns `raw` as a tuple of strings.

  Args:
    raw: Manifest value expected to be a JSON list of strings.
    label: Case and field label used in error messages.

  Returns:
    Tuple of the list's string items.

  Raises:
    ValueError: If `raw` is not a list or contains a non-string item.
  """
  items: list[str] = []
  for item in _require_sequence(raw, label):
    if not isinstance(item, str):
      raise ValueError(f'{label} entry must be str: {item!r}')
    items.append(item)
  return tuple(items)


@dataclasses.dataclass(frozen=True, slots=True)
class _CaseExpectations:
  """Validated expectations for one manifest case under one backend mode."""

  expect_ok: bool | None
  must_flag: tuple[Mapping[str, object], ...]
  must_not_flag: tuple[str, ...]
  must_not_flag_lines: tuple[int, ...]


@dataclasses.dataclass(frozen=True, slots=True)
class _ManifestCase:
  """One schema-validated golden corpus manifest case."""

  case_id: str
  file: str
  profile: str
  syntax: str
  strict: bool
  require_footers: bool
  style_as_info: bool
  disabled_rules: tuple[str, ...]
  glossary: tuple[str, ...]
  expectations: Mapping[str, _CaseExpectations]


def _validate_manifest_line_bounds(
    test_case: unittest.TestCase,
    case: _ManifestCase,
    raw_lines: Sequence[str],
) -> None:
  """Asserts every manifest line number is in bounds and targets prose."""
  for backend_mode, expectations in case.expectations.items():
    lines_label = f'{case.case_id}:{backend_mode}_must_not_flag_lines'
    for line_no in expectations.must_not_flag_lines:
      _assert_valid_line_no(test_case, lines_label, line_no, raw_lines)
    flag_label = f'{case.case_id}:{backend_mode}_must_flag'
    for req in expectations.must_flag:
      if (line_no := req.get('line')) is not None:
        _assert_valid_line_no(test_case, flag_label, line_no, raw_lines)


def _parse_requirement(req: object, label: str) -> Mapping[str, object]:
  """Validates one `<backend>_must_flag` requirement object."""
  if not isinstance(req, Mapping):
    raise ValueError(f'{label} entry must be an object: {req!r}')
  unknown_req = sorted(set(req) - _VALID_MANIFEST_REQ_KEYS)
  if unknown_req:
    raise ValueError(
        f'{label}: unknown requirement keys {unknown_req!r}; '
        f'valid keys: {sorted(_VALID_MANIFEST_REQ_KEYS)!r}'
    )
  rule = req.get('rule')
  if not isinstance(rule, str) or not rule.strip():
    raise ValueError(f'{label}: missing non-empty "rule" in {req!r}')
  if 'match_contains' in req and not isinstance(req['match_contains'], str):
    raise ValueError(f'{label}: "match_contains" must be a string in {req!r}')
  severity = req.get('severity')
  if 'severity' in req and (
      not isinstance(severity, str) or severity not in _MANIFEST_SEVERITIES
  ):
    raise ValueError(
        f'{label}: "severity" must be one of '
        f'{sorted(_MANIFEST_SEVERITIES)!r} in {req!r}'
    )
  line = req.get('line')
  if 'line' in req and (not isinstance(line, int) or isinstance(line, bool)):
    raise ValueError(f'{label}: "line" must be an integer in {req!r}')
  return req


def _parse_case_expectations(
    case: Mapping[str, object],
    case_id: str,
    backend_mode: str,
) -> _CaseExpectations:
  """Parses and validates a manifest case's expectations for `backend_mode`.

  Args:
    case: Raw manifest case object whose keys already passed the schema check.
    case_id: Manifest case ID used in error messages.
    backend_mode: Backend whose prefixed keys (`<backend_mode>_must_flag`,
      `expect_ok_<backend_mode>`, and so on) to parse.

  Returns:
    Validated `_CaseExpectations`.

  Raises:
    ValueError: If any expectation list is null, has the wrong shape, or holds
      an item of the wrong type.
  """
  must_flag_key = f'{backend_mode}_must_flag'
  must_not_flag_key = f'{backend_mode}_must_not_flag'
  lines_key = f'{backend_mode}_must_not_flag_lines'
  must_flag = tuple(
      _parse_requirement(req, f'{case_id}:{must_flag_key}')
      for req in _require_sequence(
          case.get(must_flag_key, ()), f'{case_id}:{must_flag_key}'
      )
  )
  must_not_flag_lines: list[int] = []
  for item in _require_sequence(
      case.get(lines_key, ()), f'{case_id}:{lines_key}'
  ):
    if not isinstance(item, int) or isinstance(item, bool):
      raise ValueError(f'{case_id}:{lines_key} entry must be int: {item!r}')
    must_not_flag_lines.append(item)
  expect_ok = case.get(f'expect_ok_{backend_mode}')
  return _CaseExpectations(
      expect_ok=expect_ok if isinstance(expect_ok, bool) else None,
      must_flag=must_flag,
      must_not_flag=_require_str_tuple(
          case.get(must_not_flag_key, ()), f'{case_id}:{must_not_flag_key}'
      ),
      must_not_flag_lines=tuple(must_not_flag_lines),
  )


def _require_case_str(
    case: Mapping[str, object], key: str, label: str, default: str
) -> str:
  value = case.get(key, default)
  if not isinstance(value, str) or not value.strip():
    raise ValueError(f'{label}: "{key}" must be a non-empty string')
  return value


def _parse_manifest_case(
    idx: int, case: object, manifest_path: str
) -> _ManifestCase:
  """Validates one manifest case and every backend's expectations."""
  if not isinstance(case, Mapping):
    raise ValueError(f'{manifest_path}: case[{idx}] must be an object')
  missing = sorted(_REQUIRED_MANIFEST_CASE_KEYS - set(case))
  if missing:
    raise ValueError(
        f'{manifest_path}: case[{idx}] missing required keys {missing!r}'
    )
  case_id = _require_case_str(case, 'id', f'{manifest_path}: case[{idx}]', '')
  unknown_keys = sorted(set(case) - _VALID_MANIFEST_CASE_KEYS)
  if unknown_keys:
    raise ValueError(
        f'{case_id}: unknown manifest keys {unknown_keys!r}; '
        f'valid keys: {sorted(_VALID_MANIFEST_CASE_KEYS)!r}'
    )
  for bool_key in _MANIFEST_BOOL_KEYS:
    if bool_key in case and not isinstance(case[bool_key], bool):
      raise ValueError(
          f'{case_id}:{bool_key}: expected bool, got {case[bool_key]!r}'
      )
  return _ManifestCase(
      case_id=case_id,
      file=_require_case_str(case, 'file', case_id, ''),
      profile=_require_case_str(case, 'profile', case_id, 'human-doc'),
      syntax=_require_case_str(case, 'syntax', case_id, 'auto'),
      strict=case.get('strict') is True,
      require_footers=case.get('require_footers') is not False,
      style_as_info=case.get('style_as_info') is True,
      disabled_rules=_require_str_tuple(
          case.get('disabled_rules', ()), f'{case_id}:disabled_rules'
      ),
      glossary=_require_str_tuple(
          case.get('glossary', ()), f'{case_id}:glossary'
      ),
      expectations={
          backend_mode: _parse_case_expectations(case, case_id, backend_mode)
          for backend_mode in _MANIFEST_BACKENDS
      },
  )


def _validate_manifest_schema(
    manifest: object, manifest_path: str
) -> tuple[_ManifestCase, ...]:
  """Validates a manifest against the unified prefixed-key schema.

  Args:
    manifest: Parsed `manifest.json` payload.
    manifest_path: Manifest path used in error messages.

  Returns:
    Validated cases in manifest order.

  Raises:
    ValueError: On unknown keys, a `version` other than `'1'`, empty `cases`,
      non-bool flags, null or malformed lists, or invalid requirements.
  """
  if not isinstance(manifest, Mapping):
    raise ValueError(f'{manifest_path}: expected JSON object at top level')
  unknown_top = sorted(set(manifest) - _VALID_MANIFEST_KEYS)
  if unknown_top:
    raise ValueError(
        f'{manifest_path}: unknown top-level manifest keys {unknown_top!r}; '
        f'valid keys: {sorted(_VALID_MANIFEST_KEYS)!r}'
    )
  if manifest.get('version') != _MANIFEST_VERSION:
    raise ValueError(
        f'{manifest_path}: manifest "version" must be '
        f'{_MANIFEST_VERSION!r}, got {manifest.get("version")!r}'
    )
  raw_cases = manifest.get('cases')
  if (
      not isinstance(raw_cases, Sequence)
      or isinstance(raw_cases, str)
      or not raw_cases
  ):
    raise ValueError(
        f'{manifest_path}: manifest "cases" must be a non-empty list'
    )
  return tuple(
      _parse_manifest_case(idx, case, manifest_path)
      for idx, case in enumerate(raw_cases)
  )


def run_corpus_manifest(
    test_case: unittest.TestCase,
    manifest_path: str,
    *,
    backend_mode: Literal['structural', 'vale', 'harper'],
    overlay_dir: str | None = None,
    config: models.CompiledConfig | None = None,
) -> None:
  """Runs and validates every fixture case declared in a golden corpus manifest.

  The whole manifest passes a schema check before any case lints, so every
  backend's expectations are validated even when only one backend runs.
  `expect_ok_<backend_mode>` checks the combined `LintResult.ok` across
  structural rules and the enabled backend, while `<backend_mode>_must_flag`,
  `<backend_mode>_must_not_flag`, and `<backend_mode>_must_not_flag_lines`
  only see findings whose `backend` is `backend_mode` (all findings in
  `'structural'` mode). A case can therefore expect `ok=False` from structural
  errors while `<backend_mode>_must_not_flag` keeps the backend's own findings
  clean.

  Args:
    test_case: Active `unittest.TestCase` used for subTests and assertions.
    manifest_path: Path to a golden corpus `manifest.json` file.
    backend_mode: Backend slice to assert (`'structural'`, `'vale'`, or
      `'harper'`).
    overlay_dir: Optional non-empty overlay directory on disk, or None.
    config: Optional precompiled `CompiledConfig`, or None (defaults to
      `base_config()` when both `overlay_dir` and `config` are None).

  Raises:
    ValueError: If `backend_mode` is unsupported, both `overlay_dir` and
      `config` are provided, `overlay_dir` is empty, or the manifest violates
      the unified prefixed key schema.
  """
  if backend_mode not in _MANIFEST_BACKENDS:
    raise ValueError(f'Unsupported backend_mode: {backend_mode!r}')
  if overlay_dir is not None and config is not None:
    raise ValueError('Specify at most one of overlay_dir or config.')
  _reject_empty_overlay_dir(overlay_dir)

  resolved_config = (
      base_config() if overlay_dir is None and config is None else config
  )
  testdata_dir = os.path.dirname(manifest_path)
  with open(manifest_path, encoding='utf-8') as manifest_file:
    manifest = json.load(manifest_file)
  cases = _validate_manifest_schema(manifest, manifest_path)

  for case in cases:
    with test_case.subTest(case=case.case_id):
      fixture_path = os.path.join(testdata_dir, case.file)
      with open(fixture_path, encoding='utf-8') as fixture_file:
        text = fixture_file.read()
      _validate_manifest_line_bounds(test_case, case, text.splitlines())
      expectations = case.expectations[backend_mode]
      result = lint_prose.lint_text(
          text,
          filename=case.file,
          profile=case.profile,
          syntax=case.syntax,
          strict=case.strict,
          require_footers=case.require_footers,
          style_as_info=case.style_as_info,
          disabled_rules=case.disabled_rules,
          glossary=case.glossary,
          overlay_dir=overlay_dir,
          config=resolved_config,
          use_vale=backend_mode == 'vale',
          use_harper=backend_mode == 'harper',
          use_user_glossary=False,
      )
      if backend_mode != 'structural':
        test_case.assertIn(
            backend_mode,
            result.backends,
            msg=f'{case.case_id}: skipped={dict(result.skipped_backends)!r}',
        )
      if expectations.expect_ok is not None:
        test_case.assertEqual(
            result.ok,
            expectations.expect_ok,
            msg=f'{case.case_id}:\n{format_findings(result.findings)}',
        )
      if backend_mode == 'structural':
        scoped_findings = result.findings
      else:
        scoped_findings = tuple(
            finding
            for finding in result.findings
            if finding.backend == backend_mode
        )
      assert_corpus_expectations(
          test_case,
          case.case_id,
          scoped_findings,
          must_flag=expectations.must_flag,
          must_not_flag=expectations.must_not_flag,
          must_not_flag_lines=expectations.must_not_flag_lines,
      )
