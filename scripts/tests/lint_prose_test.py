"""CLI, packaging, symlink, and host-Vale integration tests for lint_prose."""

import io
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, '..', '..'))
_AI_CONFIG_DIR = os.path.join(_DOTFILES_ROOT, 'config', 'ai')
_LINT_PROSE_DIR = os.path.join(_AI_CONFIG_DIR, 'lint_prose')
if _AI_CONFIG_DIR not in sys.path:
  sys.path.insert(0, _AI_CONFIG_DIR)

from lint_prose import lint_prose  # pylint: disable=g-import-not-at-top


def _rules(result: lint_prose.LintResult) -> list[str]:
  return [finding.rule for finding in result.findings]


class CliPackagingAndSymlinkTest(unittest.TestCase):

  def test_direct_python_s_b_execution_and_json_v1_output(self):
    cli_path = os.path.join(_LINT_PROSE_DIR, 'lint_prose.py')
    self.assertTrue(bool(os.stat(cli_path).st_mode & stat.S_IXUSR))

    proc = subprocess.run(
        [
            sys.executable,
            '-S',
            '-B',
            cli_path,
            '--no-vale',
            '--format=json',
            '-',
        ],
        input='Simple prose — with em-dash.\n',
        text=True,
        capture_output=True,
        check=False,
    )
    self.assertEqual(proc.returncode, 1, msg=proc.stderr)
    payload = json.loads(proc.stdout)
    self.assertEqual(payload['version'], '1')
    self.assertEqual(payload['counts']['errors'], 1)
    self.assertEqual(payload['findings'][0]['file'], '<stdin>')
    self.assertEqual(payload['findings'][0]['rule'], 'em-dash')

  def test_symlink_cli_invocation_resolves_sibling_modules(self):
    cli_path = os.path.join(_LINT_PROSE_DIR, 'lint_prose.py')
    with tempfile.TemporaryDirectory() as tmp_dir:
      link_path = os.path.join(tmp_dir, 'lint_prose')
      os.symlink(cli_path, link_path)
      proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              link_path,
              '--no-vale',
              '--format=json',
              '-',
          ],
          input='Clean prose sentence.\n',
          text=True,
          capture_output=True,
          check=False,
      )
      self.assertEqual(proc.returncode, 0, msg=proc.stderr)
      self.assertTrue(json.loads(proc.stdout)['ok'])

  def test_cas_individual_file_symlink_farm_invocation(self):
    # Simulates a content-addressed symlink tree where each file points to a
    # hash-named blob in an unrelated directory (so realpath loses siblings).
    with tempfile.TemporaryDirectory() as tmp_dir:
      blobs_dir = os.path.join(tmp_dir, 'blobs')
      farm_dir = os.path.join(tmp_dir, 'runfiles', 'lint_prose')
      os.makedirs(blobs_dir)
      os.makedirs(farm_dir)

      for idx, filename in enumerate(sorted(os.listdir(_LINT_PROSE_DIR))):
        src_path = os.path.join(_LINT_PROSE_DIR, filename)
        if not os.path.isfile(src_path):
          continue
        if not (filename.endswith('.py') or filename == 'profiles.json'):
          continue
        blob_path = os.path.join(blobs_dir, f'sha256_blob_{idx:02d}')
        shutil.copyfile(src_path, blob_path)
        os.symlink(blob_path, os.path.join(farm_dir, filename))

      farm_cli = os.path.join(farm_dir, 'lint_prose.py')
      proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              farm_cli,
              '--no-vale',
              '--format=json',
              '-',
          ],
          input='Clean sentence with `HTTP 403`.\n',
          text=True,
          capture_output=True,
          check=False,
      )
      self.assertEqual(proc.returncode, 0, msg=proc.stderr)
      payload = json.loads(proc.stdout)
      self.assertEqual(payload['counts']['warnings'], 1)
      self.assertEqual(payload['findings'][0]['rule'], 'backticked-prose')

  def test_cli_main_exit_codes_0_1_and_strict(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      sample = os.path.join(tmp_dir, 'sample.md')
      with open(sample, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean sentence with `HTTP 403` warning.\n')

      out = io.StringIO()
      err = io.StringIO()
      with mock.patch.object(sys, 'stdout', out), mock.patch.object(
          sys, 'stderr', err
      ):
        rc_default = lint_prose.main(['--no-vale', '--format=json', sample])
      self.assertEqual(rc_default, 0)
      payload = json.loads(out.getvalue())
      self.assertEqual(payload['version'], '1')
      self.assertEqual(payload['profile'], 'human-doc')
      self.assertEqual(payload['backends'], ['structural'])
      self.assertEqual(payload['skipped_backends'], {})
      self.assertTrue(payload['ok'])
      self.assertEqual(
          payload['counts'], {'errors': 0, 'warnings': 1, 'info': 0}
      )

      out_strict = io.StringIO()
      with mock.patch.object(sys, 'stdout', out_strict):
        rc_strict = lint_prose.main(
            ['--no-vale', '--strict', '--format=json', sample]
        )
      self.assertEqual(rc_strict, 1)
      self.assertFalse(json.loads(out_strict.getvalue())['ok'])

  def test_cli_main_error_exit_code_2(self):
    cases = (
        ('missing_file', ['/nonexistent/file.md']),
        ('missing_overlay', ['--overlay=/nonexistent/overlay', '-']),
        ('unknown_flag', ['--unknown-flag']),
    )
    for name, argv in cases:
      with self.subTest(case=name):
        err = io.StringIO()
        with mock.patch.object(sys, 'stderr', err):
          self.assertEqual(lint_prose.main(argv), 2)


@unittest.skipUnless(shutil.which('vale'), 'vale binary not installed on PATH')
class HostValeCanaryTest(unittest.TestCase):

  def test_vale_inline_directives_and_org_mode(self):
    doc = (
        '<!-- keep -->\n'
        'We leverage tools — nicely. I hope this helps.\n'
        '<!-- /keep -->\n\n'
        '<!-- lint-prose: disable [em-dash, cashpw.Slop] -->\n'
        'We leverage tools — again.\n'
        '<!-- lint-prose: enable -->\n\n'
        '<!-- vale off -->\n'
        'We leverage tools — third time.\n'
        '<!-- vale on -->\n'
    )
    result = lint_prose.lint_text(doc, use_vale=True)
    self.assertIn('vale', result.backends)
    self.assertEqual(
        [finding.rule for finding in result.findings if finding.line == 2],
        ['chatbot-residue'],
    )
    self.assertEqual(
        [finding for finding in result.findings if finding.line == 6], []
    )
    self.assertEqual(
        [finding.rule for finding in result.findings if finding.line == 10],
        ['em-dash'],
    )

  def test_vale_no_global_isolation_canary(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      hostile_xdg = os.path.join(tmp_dir, 'xdg')
      canary_style = os.path.join(hostile_xdg, 'vale', 'styles', 'Canary')
      os.makedirs(canary_style)
      with open(
          os.path.join(canary_style, 'Leak.yml'), 'w', encoding='utf-8'
      ) as file_obj:
        file_obj.write(
            'extends: existence\n'
            'message: "Global config leaked!"\n'
            'level: error\n'
            'tokens:\n'
            '  - canaryword\n'
        )
      hostile_ini = os.path.join(hostile_xdg, 'vale', '.vale.ini')
      with open(hostile_ini, 'w', encoding='utf-8') as file_obj:
        file_obj.write(
            'StylesPath = styles\n'
            'MinAlertLevel = suggestion\n\n'
            '[*]\n'
            'BasedOnStyles = Canary\n'
        )
      with mock.patch.dict(
          os.environ,
          {
              'XDG_CONFIG_HOME': hostile_xdg,
              'VALE_CONFIG_PATH': hostile_ini,
              'VALE_STYLES_PATH': os.path.join(hostile_xdg, 'vale', 'styles'),
          },
      ):
        result = lint_prose.lint_text(
            'A clean canaryword sentence.\n', use_vale=True
        )
      self.assertIn('vale', result.backends)
      self.assertEqual(
          [
              finding
              for finding in result.findings
              if finding.rule.startswith('Canary.')
          ],
          [],
      )

  def test_vale_overlay_work_style_and_vocab_canary(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay = os.path.join(tmp_dir, 'overlay')
      os.makedirs(os.path.join(overlay, 'vale_styles', 'work'))
      os.makedirs(os.path.join(overlay, 'vale_styles', 'vocab'))
      with open(
          os.path.join(overlay, 'vale_styles', 'work', 'CustomBuzz.yml'),
          'w',
          encoding='utf-8',
      ) as file_obj:
        file_obj.write(
            'extends: existence\n'
            'message: "Avoid synthetic buzzword \'%s\'."\n'
            'level: warning\n'
            'tokens:\n'
            '  - synergetic\n'
        )
      with open(
          os.path.join(overlay, 'vale_styles', 'vocab', 'accept.txt'),
          'w',
          encoding='utf-8',
      ) as file_obj:
        file_obj.write('AcmeTool\n')

      doc_md = '# Using AcmeTool cleanly\n\nAvoid synergetic phrasing.\n'
      result = lint_prose.lint_text(
          doc_md, profile='human-doc', overlay_dir=overlay, use_vale=True
      )
      self.assertIn('vale', result.backends)
      self.assertIn('work.CustomBuzz', _rules(result))
      self.assertEqual(
          [
              finding
              for finding in result.findings
              if finding.rule == 'cashpw.Headings'
          ],
          [],
      )


if __name__ == '__main__':
  unittest.main()
