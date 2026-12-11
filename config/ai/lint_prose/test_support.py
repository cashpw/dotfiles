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

_MANIFEST_LINE_LIST_KEYS: tuple[str, ...] = (
    'structural_must_not_flag_lines',
    'vale_must_not_flag_lines',
    'harper_must_not_flag_lines',
)
_MANIFEST_REQ_LIST_KEYS: tuple[str, ...] = (
    'structural_must_flag',
    'vale_must_flag',
    'harper_must_flag',
)
_MANIFEST_BOOL_KEYS: tuple[str, ...] = (
    'strict',
    'require_footers',
    'style_as_info',
    'expect_ok_structural',
    'expect_ok_vale',
    'expect_ok_harper',
)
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
def _read_base_profiles_json() -> dict[str, object]:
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
  return copy.deepcopy(_read_base_profiles_json())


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
  """Returns a fresh synthetic overlay payload exercising all overlay fields."""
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
    glossary_terms: Sequence[str] = (),
    stats: bool = False,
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
    baseline: Maximum allowed overridable failing findings, or None.
    disabled_rules: Rule IDs (or comma-separated strings) to suppress.
    glossary_terms: Inline glossary terms or file paths.
    stats: When True, populates `LintResult.stats`.
    config: Precompiled `CompiledConfig`, or None.
    overlay: Overlay mapping compiled against base profiles, or None.
    overlay_dir: Overlay directory path on disk, or None.

  Returns:
    Hermetic structural `LintResult` (defaults to `base_config()` when `config`,
    `overlay`, and `overlay_dir` are all None).

  Raises:
    ValueError: If more than one of `config`, `overlay`, or `overlay_dir` is
      supplied.
  """
  if sum(arg is not None for arg in (config, overlay, overlay_dir)) > 1:
    raise ValueError('Specify at most one of config, overlay, or overlay_dir.')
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
      glossary=glossary_terms,
      include_stats=stats,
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
      `LINT_PROSE_GLOSSARY_PATH` and prepends an empty `--overlay=<dir>` flag
      unless `argv` already specifies `--overlay`.

  Returns:
    Immutable `CliOutcome` with exit status and captured stdout/stderr.
  """
  effective_argv = list(argv)
  stdout = io.StringIO()
  stderr = io.StringIO()
  with contextlib.ExitStack() as stack:
    if isolate_env:
      has_overlay = any(
          arg == '--overlay' or arg.startswith('--overlay=')
          for arg in effective_argv
      )
      if not has_overlay:
        empty_overlay = stack.enter_context(tempfile.TemporaryDirectory())
        effective_argv = [f'--overlay={empty_overlay}', *effective_argv]
      isolated_env = {
          key: value
          for key, value in os.environ.items()
          if key not in _ISOLATED_ENV_VARS
      }
      stack.enter_context(mock.patch.dict(os.environ, isolated_env, clear=True))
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
  """Verifies recall and precision assertions from a corpus manifest case."""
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
  test_case.assertFalse(isinstance(line_no, bool), msg=label)
  if not isinstance(line_no, int):
    return
  test_case.assertGreaterEqual(line_no, 1, msg=label)
  test_case.assertLessEqual(line_no, len(raw_lines), msg=label)
  test_case.assertTrue(
      raw_lines[line_no - 1].strip(),
      msg=f'{label} points to blank line {line_no}',
  )


def _validate_manifest_line_bounds(
    test_case: unittest.TestCase,
    case_id: str,
    case: Mapping[str, object],
    raw_lines: Sequence[str],
) -> None:
  """Asserts every manifest line number is in bounds and targets prose."""
  for field in _MANIFEST_LINE_LIST_KEYS:
    raw_line_nos = case.get(field, ())
    if not isinstance(raw_line_nos, Sequence) or isinstance(raw_line_nos, str):
      test_case.fail(f'{case_id}:{field} must be a list of integers')
    for line_no in raw_line_nos:
      _assert_valid_line_no(test_case, f'{case_id}:{field}', line_no, raw_lines)

  for field in _MANIFEST_REQ_LIST_KEYS:
    raw_reqs = case.get(field, ())
    if not isinstance(raw_reqs, Sequence) or isinstance(raw_reqs, str):
      test_case.fail(f'{case_id}:{field} must be a list of objects')
    for req in raw_reqs:
      if not isinstance(req, Mapping):
        test_case.fail(f'{case_id}:{field} entry must be an object: {req!r}')
      test_case.assertTrue(
          str(req.get('rule', '')).strip(),
          msg=f'{case_id}:{field} missing rule in {req!r}',
      )
      if (line_no := req.get('line')) is not None:
        _assert_valid_line_no(
            test_case, f'{case_id}:{field}', line_no, raw_lines
        )


def _require_sequence(raw: object, label: str) -> Sequence[object]:
  if raw is None:
    return ()
  if not isinstance(raw, Sequence) or isinstance(raw, str):
    raise ValueError(f'{label}: expected list, got {raw!r}')
  return raw


def _validate_manifest_schema(
    manifest: object, manifest_path: str
) -> Sequence[Mapping[str, object]]:
  """Validates top-level and per-case keys against the unified manifest schema."""
  if not isinstance(manifest, Mapping):
    raise ValueError(f'{manifest_path}: expected JSON object at top level')
  unknown_top = sorted(set(manifest) - _VALID_MANIFEST_KEYS)
  if unknown_top:
    raise ValueError(
        f'{manifest_path}: unknown top-level manifest keys {unknown_top!r}; '
        f'valid keys: {sorted(_VALID_MANIFEST_KEYS)!r}'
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

  cases: list[Mapping[str, object]] = []
  for idx, case in enumerate(raw_cases):
    if not isinstance(case, Mapping):
      raise ValueError(
          f'{manifest_path}: case[{idx}] must be an object, got {case!r}'
      )
    missing = sorted(_REQUIRED_MANIFEST_CASE_KEYS - set(case))
    if missing:
      raise ValueError(
          f'{manifest_path}: case[{idx}] missing required keys {missing!r}'
      )
    case_id = case['id']
    if not isinstance(case_id, str) or not case_id.strip():
      raise ValueError(
          f'{manifest_path}: case[{idx}].id must be a non-empty string'
      )
    case_file = case['file']
    if not isinstance(case_file, str) or not case_file.strip():
      raise ValueError(f'{case_id}: "file" must be a non-empty string')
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
    for req_field in _MANIFEST_REQ_LIST_KEYS:
      if req_field not in case:
        continue
      raw_reqs = _require_sequence(case[req_field], f'{case_id}:{req_field}')
      for req in raw_reqs:
        if not isinstance(req, Mapping):
          raise ValueError(
              f'{case_id}:{req_field} entry must be an object: {req!r}'
          )
        unknown_req = sorted(set(req) - _VALID_MANIFEST_REQ_KEYS)
        if unknown_req:
          raise ValueError(
              f'{case_id}:{req_field}: unknown requirement keys '
              f'{unknown_req!r}; valid keys: '
              f'{sorted(_VALID_MANIFEST_REQ_KEYS)!r}'
          )
        rule = req.get('rule')
        if not isinstance(rule, str) or not rule.strip():
          raise ValueError(
              f'{case_id}:{req_field}: missing non-empty "rule" in {req!r}'
          )
    cases.append(case)
  return cases


def run_corpus_manifest(
    test_case: unittest.TestCase,
    manifest_path: str,
    *,
    backend_mode: Literal['structural', 'vale', 'harper'],
    overlay_dir: str | None = None,
    config: models.CompiledConfig | None = None,
) -> None:
  """Runs and validates every fixture case declared in a golden corpus manifest.

  Args:
    test_case: Active `unittest.TestCase` used for subTests and assertions.
    manifest_path: Path to a golden corpus `manifest.json` file.
    backend_mode: Backend slice to assert (`'structural'`, `'vale'`, or
      `'harper'`).
    overlay_dir: Optional overlay directory on disk, or None.
    config: Optional precompiled `CompiledConfig`, or None (defaults to
      `base_config()` when both `overlay_dir` and `config` are None).

  Raises:
    ValueError: If `backend_mode` is unsupported, both `overlay_dir` and
      `config` are provided, or the manifest violates the unified prefixed key
      schema.
  """
  if backend_mode not in ('structural', 'vale', 'harper'):
    raise ValueError(f'Unsupported backend_mode: {backend_mode!r}')
  if overlay_dir is not None and config is not None:
    raise ValueError('Specify at most one of overlay_dir or config.')

  resolved_config = (
      base_config() if overlay_dir is None and config is None else config
  )
  testdata_dir = os.path.dirname(manifest_path)
  with open(manifest_path, encoding='utf-8') as manifest_file:
    manifest = json.load(manifest_file)
  cases = _validate_manifest_schema(manifest, manifest_path)

  for case in cases:
    case_id = str(case['id'])
    with test_case.subTest(case=case_id):
      fixture_path = os.path.join(testdata_dir, str(case['file']))
      with open(fixture_path, encoding='utf-8') as fixture_file:
        text = fixture_file.read()
      _validate_manifest_line_bounds(
          test_case, case_id, case, text.splitlines()
      )
      raw_disabled = _require_sequence(
          case.get('disabled_rules'), f'{case_id}:disabled_rules'
      )
      raw_glossary = _require_sequence(
          case.get('glossary'), f'{case_id}:glossary'
      )
      result = lint_prose.lint_text(
          text,
          filename=str(case['file']),
          profile=str(case.get('profile', 'human-doc')),
          syntax=str(case.get('syntax', 'auto')),
          strict=bool(case.get('strict', False)),
          require_footers=bool(case.get('require_footers', True)),
          style_as_info=bool(case.get('style_as_info', False)),
          disabled_rules=tuple(str(item) for item in raw_disabled),
          glossary=tuple(str(item) for item in raw_glossary),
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
            msg=f'{case_id}: skipped={dict(result.skipped_backends)!r}',
        )
      expect_ok = case.get(f'expect_ok_{backend_mode}')
      if expect_ok is not None:
        test_case.assertEqual(
            result.ok,
            bool(expect_ok),
            msg=f'{case_id}:\n{format_findings(result.findings)}',
        )
      if backend_mode == 'structural':
        scoped_findings = result.findings
      else:
        scoped_findings = tuple(
            finding
            for finding in result.findings
            if finding.backend == backend_mode
        )
      must_flag_key = f'{backend_mode}_must_flag'
      must_not_flag_key = f'{backend_mode}_must_not_flag'
      must_not_flag_lines_key = f'{backend_mode}_must_not_flag_lines'
      raw_must_flag = _require_sequence(
          case.get(must_flag_key), f'{case_id}:{must_flag_key}'
      )
      raw_must_not_flag = _require_sequence(
          case.get(must_not_flag_key), f'{case_id}:{must_not_flag_key}'
      )
      raw_must_not_flag_lines = _require_sequence(
          case.get(must_not_flag_lines_key),
          f'{case_id}:{must_not_flag_lines_key}',
      )
      must_flag: list[Mapping[str, object]] = []
      for item in raw_must_flag:
        if not isinstance(item, Mapping):
          raise ValueError(
              f'{case_id}:{must_flag_key} entry must be dict: {item!r}'
          )
        must_flag.append(item)
      must_not_flag: list[str] = []
      for item in raw_must_not_flag:
        if not isinstance(item, str):
          raise ValueError(
              f'{case_id}:{must_not_flag_key} entry must be str: {item!r}'
          )
        must_not_flag.append(item)
      must_not_flag_lines: list[int] = []
      for item in raw_must_not_flag_lines:
        if not isinstance(item, int) or isinstance(item, bool):
          raise ValueError(
              f'{case_id}:{must_not_flag_lines_key} entry must be int: {item!r}'
          )
        must_not_flag_lines.append(item)
      assert_corpus_expectations(
          test_case,
          case_id,
          scoped_findings,
          must_flag=must_flag,
          must_not_flag=must_not_flag,
          must_not_flag_lines=must_not_flag_lines,
      )
