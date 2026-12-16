"""CLI, packaging, symlink, and host-Vale/Harper integration tests."""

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

from lint_prose import harper  # pylint: disable=g-import-not-at-top
from lint_prose import lint_prose  # pylint: disable=g-import-not-at-top
from lint_prose import test_support  # pylint: disable=g-import-not-at-top
from lint_prose import vale  # pylint: disable=g-import-not-at-top


def _rules(result: lint_prose.LintResult) -> list[str]:
  return [finding.rule for finding in result.findings]


class CliPackagingAndSymlinkTest(unittest.TestCase):

  def setUp(self):
    super().setUp()
    empty_overlay = tempfile.TemporaryDirectory()
    self.addCleanup(empty_overlay.cleanup)
    self._empty_overlay = empty_overlay.name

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
            '--no-harper',
            f'--overlay={self._empty_overlay}',
            '--format=json',
            '-',
        ],
        input='Simple prose — with em-dash.\n',
        text=True,
        capture_output=True,
        env=test_support.isolated_env(),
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
              '--no-harper',
              f'--overlay={self._empty_overlay}',
              '--format=json',
              '-',
          ],
          input='Clean prose sentence.\n',
          text=True,
          capture_output=True,
          env=test_support.isolated_env(),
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
      farm_styles_dir = os.path.join(farm_dir, 'vale_styles', 'cashpw')
      empty_overlay = os.path.join(tmp_dir, 'empty_overlay')
      os.makedirs(blobs_dir)
      os.makedirs(farm_styles_dir)
      os.makedirs(empty_overlay)

      blob_idx = 0
      for filename in sorted(os.listdir(_LINT_PROSE_DIR)):
        src_path = os.path.join(_LINT_PROSE_DIR, filename)
        if not os.path.isfile(src_path):
          continue
        if filename.endswith('_test.py') or filename == 'test_support.py':
          continue
        if not (filename.endswith('.py') or filename == 'profiles.json'):
          continue
        blob_path = os.path.join(blobs_dir, f'sha256_blob_{blob_idx:02d}')
        blob_idx += 1
        shutil.copyfile(src_path, blob_path)
        os.symlink(blob_path, os.path.join(farm_dir, filename))

      src_styles_dir = os.path.join(
          _DOTFILES_ROOT, 'config', 'vale', 'styles', 'cashpw'
      )
      expected_ymls = sorted(
          name for name in os.listdir(src_styles_dir) if name.endswith('.yml')
      )
      for yml_name in expected_ymls:
        blob_path = os.path.join(blobs_dir, f'sha256_blob_{blob_idx:02d}')
        blob_idx += 1
        shutil.copyfile(os.path.join(src_styles_dir, yml_name), blob_path)
        os.symlink(blob_path, os.path.join(farm_styles_dir, yml_name))

      self.assertTrue(
          os.path.isfile(os.path.join(_LINT_PROSE_DIR, 'masking_test.py'))
      )
      self.assertEqual(
          [name for name in os.listdir(farm_dir) if name.endswith('_test.py')],
          [],
      )
      self.assertFalse(
          os.path.exists(os.path.join(farm_dir, 'test_support.py'))
      )
      self.assertEqual(
          vale.resolve_base_styles_dir(farm_dir),
          os.path.realpath(farm_styles_dir),
      )
      self.assertEqual(sorted(os.listdir(farm_styles_dir)), expected_ymls)

      farm_cli = os.path.join(farm_dir, 'lint_prose.py')
      clean_env = test_support.isolated_env()
      proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              farm_cli,
              '--no-vale',
              '--no-harper',
              f'--overlay={empty_overlay}',
              '--format=json',
              '-',
          ],
          input='Clean sentence with `HTTP 403`.\n',
          text=True,
          capture_output=True,
          env=clean_env,
          check=False,
      )
      self.assertEqual(proc.returncode, 0, msg=proc.stderr)
      payload = json.loads(proc.stdout)
      self.assertEqual(payload['counts']['warnings'], 1)
      self.assertEqual(payload['findings'][0]['rule'], 'backticked-prose')

      err_proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              farm_cli,
              '--unknown-flag',
          ],
          text=True,
          capture_output=True,
          env=clean_env,
          check=False,
      )
      self.assertEqual(err_proc.returncode, 2)

  def test_cli_subprocess_stdin_filename_syntax_and_no_required_footers(self):
    cli_path = os.path.join(_LINT_PROSE_DIR, 'lint_prose.py')
    clean_env = test_support.isolated_env()
    org_doc = '#+begin_comment\nIgnored — dash.\n#+end_comment\nReal — dash.\n'
    proc = subprocess.run(
        [
            sys.executable,
            '-S',
            '-B',
            cli_path,
            '--no-vale',
            '--no-harper',
            f'--overlay={self._empty_overlay}',
            '--format=json',
            '--stdin-filename=notes.org',
            '-',
        ],
        input=org_doc,
        text=True,
        capture_output=True,
        env=clean_env,
        check=False,
    )
    self.assertEqual(proc.returncode, 1, msg=proc.stderr)
    payload = json.loads(proc.stdout)
    self.assertEqual(payload['version'], '1')
    self.assertEqual(len(payload['findings']), 1)
    self.assertEqual(payload['findings'][0]['file'], 'notes.org')
    self.assertEqual(payload['findings'][0]['line'], 4)

    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      os.makedirs(overlay_dir)
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as file_obj:
        json.dump({'required_final_footer_tags': ['TAG=req']}, file_obj)

      commit_proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              cli_path,
              '--no-vale',
              '--no-harper',
              '--profile=cl-desc',
              '--syntax=commit',
              '--no-required-footers',
              f'--overlay={overlay_dir}',
              '--format=json',
              '-',
          ],
          input=(
              'Update retry budget\n\n'
              'Caps backoff cleanly.\n\n'
              '# Please enter the commit message\n'
              '# ------------------------ >8 ------------------------\n'
              '--- a/foo.py\n'
              '-old — line\n'
          ),
          text=True,
          capture_output=True,
          env=clean_env,
          check=False,
      )
      self.assertEqual(commit_proc.returncode, 0, msg=commit_proc.stderr)
      commit_payload = json.loads(commit_proc.stdout)
      self.assertTrue(commit_payload['ok'])
      self.assertEqual(commit_payload['findings'], [])

  def test_cli_subprocess_ergonomic_flags_stats_and_style_as_info(self):
    cli_path = os.path.join(_LINT_PROSE_DIR, 'lint_prose.py')
    clean_env = test_support.isolated_env()
    doc = 'First — dash.\nSecond — dash.\n'
    proc = subprocess.run(
        [
            sys.executable,
            '-S',
            '-B',
            cli_path,
            '--no-vale',
            '--no-harper',
            f'--overlay={self._empty_overlay}',
            '--baseline=2',
            '--stats',
            '--format=json',
            '-',
        ],
        input=doc,
        text=True,
        capture_output=True,
        env=clean_env,
        check=False,
    )
    self.assertEqual(proc.returncode, 0, msg=proc.stderr)
    payload = json.loads(proc.stdout)
    self.assertTrue(payload['ok'])
    self.assertEqual(payload['stats']['errors'], 2)

    soft_proc = subprocess.run(
        [
            sys.executable,
            '-S',
            '-B',
            cli_path,
            '--no-vale',
            '--no-harper',
            f'--overlay={self._empty_overlay}',
            '--style-as-info',
            '--strict',
            '--stats',
            '-',
        ],
        input=doc,
        text=True,
        capture_output=True,
        env=clean_env,
        check=False,
    )
    self.assertEqual(soft_proc.returncode, 0, msg=soft_proc.stderr)
    self.assertIn('INFO [em-dash]', soft_proc.stdout)
    self.assertIn('stats: ', soft_proc.stdout)


@unittest.skipUnless(shutil.which('vale'), 'vale binary not installed on PATH')
class HostValeCanaryTest(unittest.TestCase):

  def setUp(self):
    super().setUp()
    empty_overlay = tempfile.TemporaryDirectory()
    self.addCleanup(empty_overlay.cleanup)
    self._empty_overlay = empty_overlay.name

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
    result = lint_prose.lint_text(
        doc,
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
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
            'A clean canaryword sentence.\n',
            overlay_dir=self._empty_overlay,
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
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
          doc_md,
          profile='human-doc',
          overlay_dir=overlay,
          use_vale=True,
          use_harper=False,
          use_user_glossary=False,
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

  def test_vale_org_blanks_all_five_leaks_and_honors_directives(self):
    org_doc = (
        '#+title: Clean title\n'
        ':PROPERTIES:\n'
        ':ID: 1234\n'
        ':END:\n'
        ':LOGBOOK:\n'
        '- We should leverage and utilize robust synergy here.\n'
        ':END:\n'
        ':REVIEW_DATA:\n'
        'Utilize seamless synergy in custom drawer.\n'
        ':END:\n'
        '#+begin_comment\n'
        'We should leverage and utilize robust synergy in comment block.\n'
        '#+end_comment\n'
        '#+begin_export html\n'
        'We should leverage and utilize robust synergy in export block.\n'
        '#+end_export\n'
        '#+begin_quote\n'
        'We should leverage and utilize robust synergy in quote block.\n'
        '#+end_quote\n'
        '* Scratch :noexport:\n'
        '** Nested Robust Synergy Heading\n'
        'We should leverage and utilize robust synergy in noexport.\n'
        '* Visible section\n'
        '# lint-prose: disable [cashpw.Slop]\n'
        'We utilize disabled slop here.\n'
        '# lint-prose: enable\n'
        '# keep\n'
        'We utilize kept slop here.\n'
        '# /keep\n'
        '# vale off\n'
        'We utilize vale-off slop here.\n'
        '# vale on\n'
        'We utilize live prose here.\n'
    )
    result = lint_prose.lint_text(
        org_doc,
        filename='notes.org',
        profile='human-doc',
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertIn('vale', result.backends)
    vale_lines = sorted({
        finding.line for finding in result.findings if finding.backend == 'vale'
    })
    self.assertEqual(vale_lines, [33], msg=str(result.findings))

  def test_vale_email_blanks_headers_mml_quotes_and_signature(self):
    email_doc = (
        'From: Alice <alice@example.com>\n'
        'Subject: Re: Utilize Robust Seamless Synergy\n'
        '--text follows this line--\n'
        'Hi Bob,\n\n'
        '> We should leverage and utilize robust seamless tools.\n\n'
        '<#part type="text/plain" filename="/tmp/utilize.txt">\n'
        '<#/part>\n\n'
        'We utilize this in our reply.\n\n'
        '-- \n'
        'Alice, utilizing seamless synergy.\n'
    )
    result = lint_prose.lint_text(
        email_doc,
        filename='*unsent mail*',
        profile='human-doc',
        syntax='email',
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertIn('vale', result.backends)
    vale_lines = sorted({
        finding.line for finding in result.findings if finding.backend == 'vale'
    })
    self.assertEqual(vale_lines, [11], msg=str(result.findings))

  def test_vale_commit_blanks_jj_hash_comments_and_scissor_diff(self):
    commit_doc = (
        'Update parser masks\n\n'
        'We utilize a direct parser.\n\n'
        'JJ: This commit contains the following changes:\n'
        'JJ:     We should leverage robust seamless changes.\n'
        '# Please Enter Commit Message For Your Changes\n'
        '# We should utilize robust synergy.\n'
        '# ------------------------ >8 ------------------------\n'
        'diff --git a/foo.py b/foo.py\n'
        '--- a/foo.py\n'
        '+We should leverage robust seamless synergy.\n'
    )
    result = lint_prose.lint_text(
        commit_doc,
        filename='COMMIT_EDITMSG',
        profile='human-doc',
        syntax='commit',
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertIn('vale', result.backends)
    vale_findings = [
        (finding.line, finding.rule)
        for finding in result.findings
        if finding.backend == 'vale'
    ]
    self.assertEqual(
        {line for line, _ in vale_findings},
        {3},
        msg=str(result.findings),
    )
    self.assertNotIn('cashpw.Headings', [rule for _, rule in vale_findings])

  def test_vale_glossary_disable_and_style_as_info(self):
    doc = '# Using AcmeTerm cleanly\n\nWe leverage tools.\n'
    result = lint_prose.lint_text(
        doc,
        glossary=('AcmeTerm',),
        disabled_rules=('cashpw.Slop',),
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertIn('vale', result.backends)
    self.assertEqual(result.findings, ())

    soft = lint_prose.lint_text(
        'We leverage tools.\n',
        style_as_info=True,
        strict=True,
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertTrue(soft.ok)
    self.assertTrue(any(f.rule == 'cashpw.Slop' for f in soft.findings))
    self.assertTrue(all(f.severity == 'info' for f in soft.findings))

  def test_vale_pos_harness_verb_and_passive_voice_precision(self):
    clean_doc = (
        'Run the test harness before upload.\n'
        'The fuzz harness caught two crashes.\n'
        'The feature is enabled by default.\n'
        'This flag is required for rollout.\n'
        'The cache is configured per cell.\n'
    )
    clean_res = lint_prose.lint_text(
        clean_doc,
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertIn('vale', clean_res.backends)
    self.assertEqual(clean_res.findings, (), msg=str(clean_res.findings))

    noisy_doc = (
        'We harness new caches to scale.\n'
        'By harnessing the power of caching, latency drops.\n'
        'The service was deployed by the team.\n'
        'Requests were routed to a fallback.\n'
        'Compute LAP once without defining it.\n'
    )
    noisy_res = lint_prose.lint_text(
        noisy_doc,
        overlay_dir=self._empty_overlay,
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertIn('vale', noisy_res.backends)
    rules_by_line = {}
    for finding in noisy_res.findings:
      rules_by_line.setdefault(finding.line, []).append(
          (finding.rule, finding.severity)
      )
    self.assertEqual(rules_by_line[1], [('cashpw.HarnessVerb', 'warning')])
    self.assertEqual(rules_by_line[2], [('cashpw.HarnessVerb', 'warning')])
    self.assertEqual(rules_by_line[3], [('cashpw.PassiveVoice', 'info')])
    self.assertEqual(rules_by_line[4], [('cashpw.PassiveVoice', 'info')])
    # Python owns acronyms; cashpw.Acronyms was retired so Vale never dupes it.
    self.assertEqual(rules_by_line[5], [('unexpanded-acronym', 'warning')])

  def test_cashpw_vale_styles_retired_rules_and_cl_desc_headings(self):
    styles_dir = os.path.join(
        _DOTFILES_ROOT, 'config', 'vale', 'styles', 'cashpw'
    )
    yml_files = sorted(
        name for name in os.listdir(styles_dir) if name.endswith('.yml')
    )
    self.assertEqual(len(yml_files), 13, msg=str(yml_files))
    self.assertNotIn('Acronyms.yml', yml_files)
    self.assertNotIn('EmDash.yml', yml_files)
    self.assertNotIn('DanglingConjunction.yml', yml_files)

    heading_doc = '# Title Case Heading\n\nClean body sentence.\n'
    with tempfile.TemporaryDirectory() as empty_dir:
      human_res = lint_prose.lint_text(
          heading_doc,
          profile='human-doc',
          overlay_dir=empty_dir,
          use_vale=True,
          use_harper=False,
          use_user_glossary=False,
      )
      cl_res = lint_prose.lint_text(
          'Fix Parser Logic\n\n# Title Case Heading\n',
          profile='cl-desc',
          require_footers=False,
          overlay_dir=empty_dir,
          use_vale=True,
          use_harper=False,
          use_user_glossary=False,
      )
    self.assertIn('vale', human_res.backends)
    self.assertIn('cashpw.Headings', _rules(human_res))
    self.assertIn('vale', cl_res.backends)
    self.assertNotIn('cashpw.Headings', _rules(cl_res))

  def test_cashpw_headings_allows_lowercase_after_colon(self):
    cases = (
        ('# Option A: normal graduation\n', False),
        ('# Fix: b/123 regression\n', False),
        ('# Root cause: the cache\n', False),
        ('# Option A: Normal graduation\n', True),
        ('# Root cause: The cache\n', True),
    )
    with tempfile.TemporaryDirectory() as empty_dir:
      for heading, expect_flag in cases:
        with self.subTest(heading=heading):
          res = lint_prose.lint_text(
              f'{heading}\nClean body sentence.\n',
              profile='human-doc',
              overlay_dir=empty_dir,
              use_vale=True,
              use_harper=False,
              use_user_glossary=False,
          )
          self.assertIn('vale', res.backends)
          self.assertEqual('cashpw.Headings' in _rules(res), expect_flag)

  def test_generic_golden_corpus_live_vale_precision_and_recall(self):
    manifest_path = os.path.join(_LINT_PROSE_DIR, 'testdata', 'manifest.json')
    test_support.run_corpus_manifest(self, manifest_path, backend_mode='vale')


@unittest.skipUnless(
    harper.resolve_harper_binary(), 'harper-cli binary not installed'
)
class HostHarperCanaryTest(unittest.TestCase):

  def test_harper_markdown_typos_directives_and_exclusions(self):
    doc = (
        '---\n'
        'title: Frontmatter teh ignored\n'
        '---\n\n'
        '# Sentence case heading with 1-5 and ...\n\n'
        '```python\n'
        'teh_code = 1\n'
        '```\n\n'
        'Clean prose with `camelCaseTypo` and camelCaseId and snake_case_id.\n'
        '<!-- lint-prose: disable-next-line harper.The -->\n'
        'Suppressed teh typo on line 13.\n'
        '<!-- keep -->\n'
        'Kept teh typo and a orange on line 15.\n'
        '<!-- /keep -->\n'
        'Live teh typo and a orange here.\n'
    )
    with tempfile.TemporaryDirectory() as empty_dir:
      result = lint_prose.lint_text(
          doc,
          filename='doc.md',
          profile='notes',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=True,
          use_user_glossary=False,
      )
    self.assertIn('harper', result.backends)
    self.assertEqual(dict(result.skipped_backends), {})
    self.assertTrue(result.ok)
    harper_findings = [f for f in result.findings if f.backend == 'harper']
    self.assertEqual(
        [(f.line, f.col, f.rule, f.match) for f in harper_findings],
        [
            (17, 6, 'harper.The', 'teh'),
            (17, 19, 'harper.AnA', 'a'),
        ],
        msg=str(harper_findings),
    )

  def test_harper_org_projection_and_exclusions(self):
    org_doc = (
        ':PROPERTIES:\n'
        ':ID: zxqvw-123\n'
        ':END:\n'
        '#+TITLE: My teh title\n'
        '#+CAPTION: My teh caption\n'
        '#+AUTHOR: Jane\n'
        '#+BEGIN_SRC python\n'
        'teh_var = 1\n'
        '#+END_SRC\n'
        '#+BEGIN_COMMENT\n'
        'Comment teh ignored.\n'
        '#+END_COMMENT\n'
        '#+BEGIN_QUOTE\n'
        'Quote teh ignored.\n'
        '#+END_QUOTE\n'
        '* Hidden :noexport:zxqvw:\n'
        'Noexport teh ignored.\n'
        '* TODO Heading with teh typo :work:\n'
        '# Comment line with teh typo\n'
        'See [[id:zxqvw-id][teh link]] and =zxqvwVerb= and ~zxqvwCode~.\n'
        '| Col | Note |\n'
        '|-----+------|\n'
        '| A | Table teh cell |\n'
    )
    with tempfile.TemporaryDirectory() as empty_dir:
      result = lint_prose.lint_text(
          org_doc,
          filename='notes.org',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=True,
          use_user_glossary=False,
      )
    self.assertIn('harper', result.backends)
    harper_findings = [f for f in result.findings if f.backend == 'harper']
    self.assertEqual(
        [(f.line, f.col, f.rule, f.match) for f in harper_findings],
        [
            (4, 13, 'harper.The', 'teh'),
            (5, 15, 'harper.The', 'teh'),
            (18, 21, 'harper.The', 'teh'),
            (20, 20, 'harper.The', 'teh'),
            (23, 13, 'harper.The', 'teh'),
        ],
        msg=str(harper_findings),
    )

  def test_harper_dictionary_glossary_acronym_plurals_and_mask_patterns(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      os.makedirs(overlay_dir)
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as ovr_f:
        json.dump(
            {
                'harper_mask_patterns': [
                    r'(?<![/\w.])short/[A-Za-z0-9._-]+',
                ]
            },
            ovr_f,
        )

      doc = 'See short/zxqvw-slug for Zxqvword and XQs details.\n'
      unlisted = lint_prose.lint_text(
          doc,
          overlay_dir=overlay_dir,
          use_vale=False,
          use_harper=True,
          use_user_glossary=False,
      )
      unlisted_matches = [
          f.match for f in unlisted.findings if f.rule == 'harper.SpellCheck'
      ]
      self.assertIn('Zxqvword', unlisted_matches)
      self.assertIn('XQs', unlisted_matches)
      self.assertNotIn('zxqvw', unlisted_matches)

      listed = lint_prose.lint_text(
          doc,
          overlay_dir=overlay_dir,
          glossary=('Zxqvword,XQ',),
          use_vale=False,
          use_harper=True,
          use_user_glossary=False,
      )
      self.assertEqual(
          [f for f in listed.findings if f.backend == 'harper'],
          [],
          msg=str(listed.findings),
      )

  def test_harper_cli_subprocess_json_strict_and_no_harper(self):
    cli_path = os.path.join(_LINT_PROSE_DIR, 'lint_prose.py')
    with tempfile.TemporaryDirectory() as tmp_dir:
      md_file = os.path.join(tmp_dir, 'sample.md')
      org_file = os.path.join(tmp_dir, 'sample.org')
      with open(md_file, 'w', encoding='utf-8') as f_md:
        f_md.write('This has teh typo.\n')
      with open(org_file, 'w', encoding='utf-8') as f_org:
        f_org.write('* TODO Heading with teh typo :tag:\n')

      clean_env = test_support.isolated_env()
      proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              cli_path,
              '--no-vale',
              f'--overlay={tmp_dir}',
              '--format=json',
              md_file,
              org_file,
          ],
          text=True,
          capture_output=True,
          env=clean_env,
          check=False,
      )
      self.assertEqual(proc.returncode, 0, msg=proc.stderr)
      payload = json.loads(proc.stdout)
      self.assertEqual(payload['version'], '1')
      self.assertEqual(payload['backends'], ['structural', 'harper'])
      self.assertEqual(payload['skipped_backends'], {})
      self.assertTrue(payload['ok'])
      self.assertEqual(
          [
              (f['file'], f['line'], f['col'], f['rule'])
              for f in payload['findings']
          ],
          [
              (md_file, 1, 10, 'harper.The'),
              (org_file, 1, 21, 'harper.The'),
          ],
      )

      strict_proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              cli_path,
              '--no-vale',
              '--strict',
              f'--overlay={tmp_dir}',
              '--format=json',
              md_file,
          ],
          text=True,
          capture_output=True,
          env=clean_env,
          check=False,
      )
      self.assertEqual(strict_proc.returncode, 1, msg=strict_proc.stderr)
      self.assertFalse(json.loads(strict_proc.stdout)['ok'])

      no_harper_proc = subprocess.run(
          [
              sys.executable,
              '-S',
              '-B',
              cli_path,
              '--no-vale',
              '--no-harper',
              f'--overlay={tmp_dir}',
              '--format=json',
              md_file,
          ],
          text=True,
          capture_output=True,
          env=clean_env,
          check=False,
      )
      self.assertEqual(no_harper_proc.returncode, 0, msg=no_harper_proc.stderr)
      nh_payload = json.loads(no_harper_proc.stdout)
      self.assertEqual(nh_payload['backends'], ['structural'])
      self.assertEqual(nh_payload['findings'], [])

  def test_generic_golden_corpus_live_harper_precision_and_recall(self):
    manifest_path = os.path.join(_LINT_PROSE_DIR, 'testdata', 'manifest.json')
    test_support.run_corpus_manifest(self, manifest_path, backend_mode='harper')


class TestSupportHarnessTest(unittest.TestCase):

  def test_base_and_overlay_configs_are_hermetic_and_deep_copied(self):
    first = test_support.load_base_data()
    first['version'] = 'mutated'
    self.assertEqual(test_support.load_base_data()['version'], '1')
    self.assertIsNone(test_support.base_config().overlay_dir)
    synth_cfg = test_support.synthetic_overlay_config()
    self.assertEqual(
        synth_cfg.profiles['cl-desc'].cl_hygiene.required_final_footer_tags,
        ('TAG=ok',),
    )

  def test_lint_structural_defaults_and_mutual_exclusion(self):
    result = test_support.lint_structural('Clean prose sentence.\n')
    self.assertEqual(result.backends, ('structural',))
    self.assertTrue(result.ok)

    with self.assertRaisesRegex(ValueError, 'at most one'):
      test_support.lint_structural(
          'Text.\n',
          config=test_support.base_config(),
          overlay=test_support.synthetic_overlay_data(),
      )
    with self.assertRaisesRegex(ValueError, 'at most one'):
      test_support.lint_structural(
          'Text.\n',
          overlay=test_support.synthetic_overlay_data(),
          overlay_dir='/tmp',
      )

    overlay_res = test_support.lint_structural(
        'See `staging` now.\n',
        overlay=test_support.synthetic_overlay_data(),
    )
    self.assertEqual(
        [finding.rule for finding in overlay_res.findings],
        ['backticked-prose'],
    )
    self.assertIn(
        'WARNING [backticked-prose]',
        test_support.format_findings(overlay_res.findings),
    )
    self.assertEqual(test_support.format_findings(()), '<no findings>')

  def test_make_exec_stub_and_run_cli_env_isolation(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      stub = test_support.make_exec_stub(tmp_dir, 'stub-tool')
      self.assertTrue(bool(os.stat(stub).st_mode & stat.S_IXUSR))
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      os.makedirs(overlay_dir)
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as overlay_file:
        json.dump({'required_final_footer_tags': ['TAG=host']}, overlay_file)
      glossary_path = os.path.join(tmp_dir, 'glossary.txt')
      with open(glossary_path, 'w', encoding='utf-8') as glossary_file:
        glossary_file.write('ZXQ\n')

      with mock.patch.dict(
          os.environ,
          {
              'LINT_PROSE_OVERLAY_DIR': overlay_dir,
              'LINT_PROSE_GLOSSARY_PATH': glossary_path,
          },
          clear=False,
      ):
        outcome = test_support.run_cli(
            [
                '--no-vale',
                '--no-harper',
                '--profile=cl-desc',
                '--format=json',
                '-',
            ],
            stdin_text='Add helper\n\nSummary text.\n',
        )
        self.assertEqual(outcome.returncode, 0, msg=outcome.stderr)
        payload = outcome.json()
        self.assertTrue(payload['ok'])
        self.assertEqual(payload['findings'], [])

        # Stripping LINT_PROSE_GLOSSARY_PATH prevents host glossary suppression.
        glossary_outcome = test_support.run_cli(
            [
                '--no-vale',
                '--no-harper',
                '--profile=human-doc',
                '--format=json',
                '-',
            ],
            stdin_text='Measure ZXQ latency.\n',
        )
        self.assertEqual(glossary_outcome.returncode, 0)
        self.assertEqual(
            [f['rule'] for f in glossary_outcome.json()['findings']],
            ['unexpanded-acronym'],
        )

        # Respect explicit --overlay even when isolate_env=True.
        explicit = test_support.run_cli(
            [
                f'--overlay={overlay_dir}',
                '--no-vale',
                '--no-harper',
                '--profile=cl-desc',
                '--format=json',
                '-',
            ],
            stdin_text='Add helper\n\nBody.\n',
        )
        self.assertEqual(explicit.returncode, 1)
        self.assertEqual(
            explicit.json()['findings'][0]['rule'], 'cl-required-footer'
        )

  def test_harper_lint_offsets_ambiguity_and_occurrence(self):
    projected = 'First line.\nSecond teh word and teh again.\n'
    first = test_support.harper_lint(
        projected, 'First', rule='Custom', suggestions=('1st',)
    )
    self.assertEqual(first['line'], 1)
    self.assertEqual(first['column'], 1)
    self.assertEqual(first['span'], {'char_start': 0, 'char_end': 5})
    self.assertEqual(first['suggestions'], ['1st'])

    with self.assertRaisesRegex(ValueError, 'appears multiple times'):
      test_support.harper_lint(projected, 'teh')
    with self.assertRaisesRegex(ValueError, 'non-empty'):
      test_support.harper_lint(projected, '')
    with self.assertRaises(ValueError):
      test_support.harper_lint(projected, 'missing')

    second_teh = test_support.harper_lint(projected, 'teh', occurrence=1)
    self.assertEqual(second_teh['line'], 2)
    self.assertEqual(second_teh['column'], 21)
    self.assertEqual(
        projected[
            second_teh['span']['char_start'] : second_teh['span']['char_end']
        ],
        'teh',
    )

  def test_run_corpus_manifest_rejects_blank_and_out_of_bounds_lines(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fixture = os.path.join(tmp_dir, 'doc.md')
      with open(fixture, 'w', encoding='utf-8') as fixture_file:
        fixture_file.write('Line one.\n\nLine three.\n')
      manifest = os.path.join(tmp_dir, 'manifest.json')
      for bad_lines, expected_msg in (
          ([2], 'points to blank line 2'),
          ([99], '99 not less than or equal to 3'),
      ):
        with open(manifest, 'w', encoding='utf-8') as manifest_file:
          json.dump(
              {
                  'version': '1',
                  'cases': [{
                      'id': 'bad_case',
                      'file': 'doc.md',
                      'structural_must_not_flag_lines': bad_lines,
                  }],
              },
              manifest_file,
          )

        class _ProbeCase(unittest.TestCase):

          def runTest(self):
            test_support.run_corpus_manifest(
                self, manifest, backend_mode='structural'
            )

        probe_result = unittest.TestResult()
        _ProbeCase().run(probe_result)
        self.assertEqual(len(probe_result.failures), 1)
        self.assertIn(expected_msg, probe_result.failures[0][1])

  def test_run_corpus_manifest_rejects_unknown_and_legacy_unprefixed_keys(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fixture = os.path.join(tmp_dir, 'doc.md')
      with open(fixture, 'w', encoding='utf-8') as fixture_file:
        fixture_file.write('Clean prose.\n')
      manifest = os.path.join(tmp_dir, 'manifest.json')
      bad_payloads = (
          (
              'legacy_expect_ok',
              {
                  'version': '1',
                  'cases': [{
                      'id': 'legacy',
                      'file': 'doc.md',
                      'expect_ok': True,
                  }],
              },
              r"unknown manifest keys \['expect_ok'\]; valid keys:",
          ),
          (
              'legacy_must_flag',
              {
                  'version': '1',
                  'cases': [{
                      'id': 'legacy',
                      'file': 'doc.md',
                      'must_flag': [{'rule': 'em-dash'}],
                  }],
              },
              r"unknown manifest keys \['must_flag'\]; valid keys:",
          ),
          (
              'unknown_case_key',
              {
                  'version': '1',
                  'cases': [{
                      'id': 'typo',
                      'file': 'doc.md',
                      'bogus_key': 1,
                  }],
              },
              r"unknown manifest keys \['bogus_key'\]; valid keys:",
          ),
          (
              'unknown_req_key',
              {
                  'version': '1',
                  'cases': [{
                      'id': 'bad_req',
                      'file': 'doc.md',
                      'structural_must_flag': [{
                          'rule': 'em-dash',
                          'match': 'x',
                      }],
                  }],
              },
              r"unknown requirement keys \['match'\]; valid keys:",
          ),
          (
              'unknown_top_key',
              {
                  'version': '1',
                  'extra_top': True,
                  'cases': [{'id': 'c', 'file': 'doc.md'}],
              },
              r"unknown top-level manifest keys \['extra_top'\]; valid keys:",
          ),
      )
      for name, payload, pattern in bad_payloads:
        with self.subTest(case=name):
          with open(manifest, 'w', encoding='utf-8') as manifest_file:
            json.dump(payload, manifest_file)
          with self.assertRaisesRegex(ValueError, pattern):
            test_support.run_corpus_manifest(
                self, manifest, backend_mode='structural'
            )


if __name__ == '__main__':
  unittest.main()
