"""Unit tests for the hermetic `lint_prose` test helpers in `test_support`."""

from collections.abc import Mapping
import json
import os
import tempfile
import unittest
from unittest import mock

from . import lint_prose
from . import models
from . import test_support

_ACRONYM_DOC = 'Compute LAP and MTR metrics cleanly.\n'
_CLI_ARGS = ('--profile=human-doc', '--no-vale', '--no-harper', '--format=json')


def _rules(result: models.LintResult) -> list[str]:
  return sorted(finding.rule for finding in result.findings)


def _tempdir(test_case: unittest.TestCase) -> str:
  tmp_dir = tempfile.TemporaryDirectory()
  test_case.addCleanup(tmp_dir.cleanup)
  return tmp_dir.name


class LintStructuralTest(unittest.TestCase):

  def test_defaults_to_base_config_and_forwards_lint_text_kwargs(self):
    result = test_support.lint_structural(_ACRONYM_DOC, include_stats=True)
    self.assertEqual(
        _rules(result), ['unexpanded-acronym', 'unexpanded-acronym']
    )
    self.assertIsNotNone(result.stats)
    glossary_result = test_support.lint_structural(
        _ACRONYM_DOC, glossary=('LAP,MTR',)
    )
    self.assertEqual(glossary_result.findings, ())
    self.assertIsNone(glossary_result.stats)

  def test_rejects_conflicting_or_empty_config_sources(self):
    with self.assertRaisesRegex(ValueError, 'at most one'):
      test_support.lint_structural(
          'Text.\n', config=test_support.base_config(), overlay={}
      )
    with self.assertRaisesRegex(ValueError, 'non-empty path'):
      test_support.lint_structural('Text.\n', overlay_dir='')


class IsolatedEnvTest(unittest.TestCase):

  def test_strips_host_vars_and_replaces_home_without_mutating_input(self):
    base = {
        'HOME': '/real/home',
        'PATH': '/bin',
        'LINT_PROSE_OVERLAY_DIR': '/overlay',
        'LINT_PROSE_GLOSSARY_PATH': '/glossary.txt',
    }
    self.assertEqual(
        test_support.isolated_env(base), {'HOME': '/real/home', 'PATH': '/bin'}
    )
    self.assertEqual(
        test_support.isolated_env(base, home='/tmp/home'),
        {'HOME': '/tmp/home', 'PATH': '/bin'},
    )
    self.assertEqual(base['HOME'], '/real/home')
    self.assertIn('LINT_PROSE_OVERLAY_DIR', base)


class RunCliTest(unittest.TestCase):

  def setUp(self):
    super().setUp()
    self._host_home = _tempdir(self)
    glossary_dir = os.path.join(self._host_home, '.config', 'lint_prose')
    os.makedirs(glossary_dir)
    self._glossary_path = os.path.join(glossary_dir, 'glossary.txt')
    with open(self._glossary_path, 'w', encoding='utf-8') as file_obj:
      file_obj.write('LAP\nMTR\n')

  def _host_env(self, **extra: str) -> dict[str, str]:
    return {**test_support.isolated_env(home=self._host_home), **extra}

  def test_host_home_glossary_applies_without_isolation(self):
    overlay_dir = _tempdir(self)
    with mock.patch.dict(os.environ, self._host_env(), clear=True):
      outcome = test_support.run_cli(
          [f'--overlay={overlay_dir}', *_CLI_ARGS, '-'],
          stdin_text=_ACRONYM_DOC,
          isolate_env=False,
      )
    self.assertEqual(outcome.returncode, 0, msg=outcome.stderr)
    self.assertEqual(outcome.json()['findings'], [])

  def test_isolation_blocks_home_and_env_glossaries(self):
    host_env = self._host_env(LINT_PROSE_GLOSSARY_PATH=self._glossary_path)
    with mock.patch.dict(os.environ, host_env, clear=True):
      outcome = test_support.run_cli([*_CLI_ARGS, '-'], stdin_text=_ACRONYM_DOC)
    payload = json.loads(outcome.stdout)
    self.assertEqual(
        sorted(finding['rule'] for finding in payload['findings']),
        ['unexpanded-acronym', 'unexpanded-acronym'],
    )

  def test_overlay_scan_stops_at_double_dash_separator(self):
    seen_argv: list[str] = []
    seen_env: dict[str, str | None] = {}

    def fake_main(argv: list[str]) -> int:
      seen_argv.extend(argv)
      seen_env['HOME'] = os.environ.get('HOME')
      seen_env['GLOSSARY'] = os.environ.get('LINT_PROSE_GLOSSARY_PATH')
      return 0

    host_env = self._host_env(LINT_PROSE_GLOSSARY_PATH=self._glossary_path)
    with mock.patch.dict(os.environ, host_env, clear=True):
      with mock.patch.object(lint_prose, 'main', side_effect=fake_main):
        outcome = test_support.run_cli(['--', '--overlay=x.md'])
    self.assertEqual(outcome.returncode, 0)
    self.assertTrue(seen_argv[0].startswith('--overlay='), msg=seen_argv)
    self.assertEqual(seen_argv[1:], ['--', '--overlay=x.md'])
    self.assertNotIn(seen_env['HOME'], (None, self._host_home))
    self.assertIsNone(seen_env['GLOSSARY'])


class HarperLintTest(unittest.TestCase):

  def test_offsets_occurrence_and_ambiguity(self):
    text = 'First line.\nSecond teh and teh.\n'
    with self.assertRaisesRegex(ValueError, 'multiple times'):
      test_support.harper_lint(text, 'teh')
    lint = test_support.harper_lint(text, 'teh', occurrence=1)
    start = text.index('teh', text.index('teh') + 1)
    self.assertEqual(lint['span'], {'char_start': start, 'char_end': start + 3})
    self.assertEqual((lint['line'], lint['column']), (2, 16))
    for bad_occurrence in (True, -1):
      with self.assertRaisesRegex(ValueError, 'non-negative'):
        test_support.harper_lint(text, 'teh', occurrence=bad_occurrence)
    with self.assertRaisesRegex(ValueError, 'non-empty'):
      test_support.harper_lint(text, '')


class RunCorpusManifestTest(unittest.TestCase):

  def _write_manifest(self, case_overrides: Mapping[str, object]) -> str:
    case = {
        'id': 'dash',
        'file': 'doc.md',
        'expect_ok_structural': False,
        'structural_must_flag': [{'rule': 'em-dash', 'line': 1}],
        'structural_must_not_flag_lines': [],
        **case_overrides,
    }
    return self._write_raw_manifest({'version': '1', 'cases': [case]})

  def _write_raw_manifest(self, manifest: object) -> str:
    corpus_dir = _tempdir(self)
    doc_path = os.path.join(corpus_dir, 'doc.md')
    with open(doc_path, 'w', encoding='utf-8') as file_obj:
      file_obj.write('One sentence \u2014 with a dash.\n')
    manifest_path = os.path.join(corpus_dir, 'manifest.json')
    with open(manifest_path, 'w', encoding='utf-8') as file_obj:
      json.dump(manifest, file_obj)
    return manifest_path

  def _run(self, manifest_path: str, **kwargs) -> None:
    # A detached TestCase has no outcome, so subTest re-raises immediately.
    test_support.run_corpus_manifest(
        unittest.TestCase(), manifest_path, backend_mode='structural', **kwargs
    )

  def test_valid_case_passes_and_missing_finding_fails(self):
    self._run(self._write_manifest({}))
    missing = self._write_manifest(
        {'structural_must_flag': [{'rule': 'unexpanded-acronym'}]}
    )
    with self.assertRaisesRegex(AssertionError, 'missing expected finding'):
      self._run(missing)

  def test_rejects_empty_overlay_dir(self):
    with self.assertRaisesRegex(ValueError, 'non-empty path'):
      self._run(self._write_manifest({}), overlay_dir='')

  def test_rejects_malformed_string_lists(self):
    for field, raw, pattern in (
        ('disabled_rules', 'em-dash', 'disabled_rules: expected list'),
        ('glossary', ['LAP', 1], 'glossary entry must be str'),
        ('structural_must_not_flag', [None], 'must_not_flag entry must be str'),
    ):
      with self.subTest(field=field):
        with self.assertRaisesRegex(ValueError, pattern):
          self._run(self._write_manifest({field: raw}))

  def test_rejects_invalid_manifest_top_level(self):
    valid_case = {'id': 'dash', 'file': 'doc.md'}
    for name, manifest, pattern in (
        ('not_object', [valid_case], 'expected JSON object'),
        (
            'unknown_key',
            {'version': '1', 'cases': [valid_case], 'extra': 1},
            r"unknown top-level manifest keys \['extra'\]",
        ),
        ('missing_version', {'cases': [valid_case]}, '"version" must be'),
        ('int_version', {'version': 1, 'cases': [valid_case]}, 'got 1'),
        ('bad_version', {'version': '2', 'cases': [valid_case]}, "got '2'"),
        ('empty_cases', {'version': '1', 'cases': []}, 'non-empty list'),
        ('null_cases', {'version': '1', 'cases': None}, 'non-empty list'),
        ('case_not_object', {'version': '1', 'cases': ['x']}, 'must be an'),
        (
            'missing_file',
            {'version': '1', 'cases': [{'id': 'dash'}]},
            r"missing required keys \['file'\]",
        ),
    ):
      with self.subTest(name=name):
        with self.assertRaisesRegex(ValueError, pattern):
          self._run(self._write_raw_manifest(manifest))

  def test_rejects_invalid_manifest_case_fields(self):
    for name, overrides, pattern in (
        ('legacy_must_flag', {'must_flag': []}, r"\['must_flag'\]"),
        ('legacy_expect_ok', {'expect_ok': True}, r"\['expect_ok'\]"),
        ('unknown_key', {'typo_key': 1}, 'unknown manifest keys'),
        ('blank_id', {'id': ' '}, '"id" must be a non-empty string'),
        ('blank_file', {'file': ''}, '"file" must be a non-empty string'),
        ('int_profile', {'profile': 3}, '"profile" must be'),
        ('int_strict', {'strict': 1}, 'strict: expected bool'),
        (
            'str_expect_ok',
            {'expect_ok_vale': 'false'},
            'expect_ok_vale: expected bool',
        ),
        ('null_must_flag', {'structural_must_flag': None}, 'expected list'),
        (
            'null_lines',
            {'harper_must_not_flag_lines': None},
            'harper_must_not_flag_lines: expected list',
        ),
        ('null_glossary', {'glossary': None}, 'glossary: expected list'),
        (
            'bool_line_entry',
            {'vale_must_not_flag_lines': [True]},
            'entry must be int',
        ),
        # Every backend's lists are validated, not only the active backend's.
        (
            'vale_must_not_flag_item',
            {'vale_must_not_flag': [1]},
            'vale_must_not_flag entry must be str',
        ),
        (
            'harper_must_not_flag_null',
            {'harper_must_not_flag': None},
            'harper_must_not_flag: expected list',
        ),
    ):
      with self.subTest(name=name):
        with self.assertRaisesRegex(ValueError, pattern):
          self._run(self._write_manifest(overrides))

  def test_rejects_invalid_must_flag_requirements(self):
    for name, req, pattern in (
        ('not_object', 'em-dash', 'entry must be an object'),
        ('missing_rule', {'line': 1}, 'missing non-empty "rule"'),
        ('blank_rule', {'rule': ' '}, 'missing non-empty "rule"'),
        ('unknown_key', {'rule': 'em-dash', 'col': 1}, 'unknown requirement'),
        (
            'bad_severity',
            {'rule': 'em-dash', 'severity': 'fatal'},
            '"severity" must be one of',
        ),
        (
            'suggestion_severity',
            {'rule': 'em-dash', 'severity': 'suggestion'},
            '"severity" must be one of',
        ),
        (
            'int_match_contains',
            {'rule': 'em-dash', 'match_contains': 1},
            '"match_contains" must be a string',
        ),
        (
            'str_line',
            {'rule': 'em-dash', 'line': '1'},
            '"line" must be an integer',
        ),
    ):
      with self.subTest(name=name):
        with self.assertRaisesRegex(ValueError, pattern):
          self._run(self._write_manifest({'harper_must_flag': [req]}))


if __name__ == '__main__':
  unittest.main()
