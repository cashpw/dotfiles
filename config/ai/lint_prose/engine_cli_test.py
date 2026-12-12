"""Pure-stdlib tests for engine orchestration, CLI, formatting, and corpus."""

from collections.abc import Callable
import dataclasses
import json
import os
import subprocess
import tempfile
from typing import Any
import unittest
from unittest import mock

from . import config
from . import engine
from . import harper
from . import lint_prose
from . import mask_inline
from . import models
from . import test_support
from . import vale


class EngineOrchestrationTest(unittest.TestCase):

  def test_passing_both_config_and_overlay_dir_raises_and_config_owns_overlay(
      self,
  ):
    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay = os.path.join(tmp_dir, 'overlay')
      os.makedirs(os.path.join(overlay, 'vale_styles', 'work'))
      with open(
          os.path.join(overlay, 'overlay.json'), 'w', encoding='utf-8'
      ) as file_obj:
        json.dump({}, file_obj)

      compiled = lint_prose.load_config(overlay_dir=overlay)
      self.assertEqual(compiled.overlay_dir, os.path.realpath(overlay))

      with self.assertRaisesRegex(ValueError, 'Cannot specify both config'):
        lint_prose.lint_text(
            'Clean.\n',
            use_vale=False,
            use_harper=False,
            use_user_glossary=False,
            overlay_dir=overlay,
            config=compiled,
        )
      with self.assertRaisesRegex(ValueError, 'Cannot specify both config'):
        lint_prose.lint_files(
            ['-'],
            use_vale=False,
            use_harper=False,
            use_user_glossary=False,
            overlay_dir=overlay,
            config=compiled,
        )

      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      captured_ini: list[str] = []

      def fake_run(cmd, **_kwargs):
        config_arg = next(arg for arg in cmd if arg.startswith('--config='))
        with open(config_arg.split('=', 1)[1], encoding='utf-8') as ini_file:
          captured_ini.append(ini_file.read())
        return subprocess.CompletedProcess(
            args=cmd, returncode=0, stdout='{}', stderr=''
        )

      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=fake_run
      ):
        result = lint_prose.lint_text(
            'Clean.\n',
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
            config=compiled,
        )
      self.assertEqual(result.backends, ('structural', 'vale'))
      self.assertEqual(len(captured_ini), 1)
      self.assertIn('BasedOnStyles = cashpw, work', captured_ini[0])

  def test_disable_suppresses_overridable_but_not_safety(self):
    text = (
        'Line — dash and `HTTP 403` plus missing [^1] and oaicite:123 leak.\n'
    )
    result = test_support.lint_structural(
        text,
        disabled_rules=(
            'EM-DASH,backticked-prose',
            'footnote-integrity',
            'ai-citation-leak',
        ),
    )
    self.assertFalse(result.ok)
    self.assertEqual(
        [finding.rule for finding in result.findings],
        ['ai-citation-leak'],
        msg=test_support.format_findings(result.findings),
    )

  def test_profile_disabled_rules_suppresses_overridable_but_never_safety(self):
    compiled = test_support.compile_test_config({
        'profiles': {
            'human-doc': {
                'disabled_rules': [
                    'EM-DASH',
                    'typography',
                    'nested-bullet-depth',
                    'ai-citation-leak',
                ]
            }
        }
    })
    text = (
        'Line \u2014 dash with curly \u201cquote\u201d, `HTTP 403`, and'
        ' oaicite:123 leak.\n\n'
        '- Level one\n'
        '  - Level two\n'
        '    - Level three\n'
    )
    result = test_support.lint_structural(
        text, profile='human-doc', config=compiled
    )
    self.assertFalse(result.ok)
    self.assertEqual(
        [finding.rule for finding in result.findings],
        ['backticked-prose', 'ai-citation-leak'],
        msg=test_support.format_findings(result.findings),
    )

    # Direct `lint_document` callers also honor profile `disabled_rules`.
    doc = mask_inline.mask_markdown(text, 'doc.md')
    doc_findings = engine.lint_document(doc, compiled, profile='human-doc')
    self.assertCountEqual(
        [finding.rule for finding in doc_findings],
        ['backticked-prose', 'ai-citation-leak'],
        msg=test_support.format_findings(doc_findings),
    )

    # Combining profile `disabled_rules` with CLI `--disable` merges both while
    # still preserving `non_overridable=True` safety rules.
    combined = test_support.lint_structural(
        text,
        profile='human-doc',
        config=compiled,
        disabled_rules=('backticked-prose',),
    )
    self.assertFalse(combined.ok)
    self.assertEqual(
        [finding.rule for finding in combined.findings],
        ['ai-citation-leak'],
        msg=test_support.format_findings(combined.findings),
    )

    # `safety_only=True` with profile `disabled_rules` still reports safety.
    safety_only = test_support.lint_structural(
        text, profile='human-doc', config=compiled, safety_only=True
    )
    self.assertFalse(safety_only.ok)
    self.assertEqual(
        [finding.rule for finding in safety_only.findings],
        ['ai-citation-leak'],
        msg=test_support.format_findings(safety_only.findings),
    )

  def test_profile_disabled_rules_forwards_vale_and_harper_rules(self):
    compiled = test_support.compile_test_config({
        'profiles': {
            'human-doc': {
                'disabled_rules': [
                    'em-dash',
                    'cashpw.Slop',
                    # Mixed case covers case-insensitive `harper.` routing.
                    'HARPER.LongSentences',
                ]
            }
        }
    })
    text = 'Zxq word and teh typo \u2014 with dash.\n'
    projected = harper.prepare_harper_input(mask_inline.mask_markdown(text))
    # Both stubs emit one disabled and one enabled finding so the post-backend
    # disabled-rule filter is exercised, not only the backend arguments.
    vale_stdout = json.dumps({
        'stdin.md': [
            {
                'Check': 'cashpw.Slop',
                'Severity': 'error',
                'Line': 1,
                'Span': [1, 3],
                'Match': 'Zxq',
                'Message': 'Disabled Vale rule.',
            },
            {
                'Check': 'cashpw.Weasel',
                'Severity': 'warning',
                'Line': 1,
                'Span': [5, 8],
                'Match': 'word',
                'Message': 'Enabled Vale rule.',
            },
        ]
    })
    harper_stdout = json.dumps([{
        'file': '0000.md',
        'lints': [
            test_support.harper_lint(
                projected, 'teh', rule='LongSentences', message='Disabled.'
            ),
            test_support.harper_lint(
                projected, 'Zxq', rule='SpellCheck', message='Enabled.'
            ),
        ],
    }])
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      fake_harper = test_support.make_exec_stub(
          tmp_dir, 'harper-cli', body='#!/bin/sh\nprintf "[]"\n'
      )
      captured_ini: list[str] = []
      captured_harper_cmds: list[list[str]] = []

      def fake_run(cmd, **_kwargs):
        if cmd[0] == fake_vale:
          config_arg = next(arg for arg in cmd if arg.startswith('--config='))
          with open(config_arg.split('=', 1)[1], encoding='utf-8') as ini_file:
            captured_ini.append(ini_file.read())
          return subprocess.CompletedProcess(
              args=cmd, returncode=0, stdout=vale_stdout, stderr=''
          )
        captured_harper_cmds.append(list(cmd))
        return subprocess.CompletedProcess(
            args=cmd, returncode=1, stdout=harper_stdout, stderr=''
        )

      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=fake_run
      ):
        result = lint_prose.lint_text(
            text,
            profile='human-doc',
            config=compiled,
            use_vale=True,
            use_harper=True,
            use_user_glossary=False,
            vale_bin=fake_vale,
            harper_bin=fake_harper,
        )

    self.assertEqual(
        sorted(finding.rule for finding in result.findings),
        ['cashpw.Weasel', 'harper.SpellCheck'],
        msg=test_support.format_findings(result.findings),
    )
    self.assertEqual(result.backends, ('structural', 'vale', 'harper'))
    self.assertEqual(len(captured_ini), 1)
    self.assertIn('cashpw.Slop = NO', captured_ini[0])
    self.assertNotIn('LongSentences = NO', captured_ini[0])
    self.assertNotIn('em-dash = NO', captured_ini[0])
    self.assertEqual(len(captured_harper_cmds), 1)
    harper_cmd = captured_harper_cmds[0]
    ignore_val = harper_cmd[harper_cmd.index('--ignore') + 1]
    self.assertIn('LongSentences', ignore_val.split(','))
    self.assertNotIn('cashpw.Slop', ignore_val)
    self.assertNotIn('em-dash', ignore_val)

  def test_cl_desc_child_profile_keeps_cl_spans_and_safety_only_footers(self):
    compiled = test_support.compile_test_config({
        'profiles': {'cl-child': {'extends': 'cl-desc'}},
        'footer_ignore_prefixes': ['Ignored-Trailer:'],
        'required_final_footer_tags': ['TAG=agy'],
    })
    texts = {
        'missing_footer': 'Update parser\n\nFix the parser.\n\nBUG=123\n',
        'footer_then_ignored_prefix': (
            'Update parser\n\nFix the parser.\n\nMARKDOWN=true\nTAG=agy\n'
            'Ignored-Trailer: kept after the footers\n'
        ),
    }
    for case_name, text in texts.items():
      for safety_only in (False, True):
        with self.subTest(case=case_name, safety_only=safety_only):
          parent = test_support.lint_structural(
              text, profile='cl-desc', config=compiled, safety_only=safety_only
          )
          child = test_support.lint_structural(
              text, profile='cl-child', config=compiled, safety_only=safety_only
          )
          self.assertEqual(
              child.findings,
              parent.findings,
              msg=test_support.format_findings(child.findings),
          )

    missing = test_support.lint_structural(
        texts['missing_footer'],
        profile='cl-child',
        config=compiled,
        safety_only=True,
    )
    self.assertIn(
        'cl-required-footer',
        [finding.rule for finding in missing.findings],
        msg=test_support.format_findings(missing.findings),
    )

  def test_baseline_gates_overridable_and_never_masks_safety(self):
    two_dashes = 'First — dash.\nSecond — dash.\n'
    self.assertFalse(test_support.lint_structural(two_dashes, baseline=1).ok)
    self.assertTrue(test_support.lint_structural(two_dashes, baseline=2).ok)

    strict_text = 'First — dash.\nStatus `HTTP 403`.\n'
    self.assertTrue(test_support.lint_structural(strict_text, baseline=1).ok)
    self.assertFalse(
        test_support.lint_structural(strict_text, strict=True, baseline=1).ok
    )
    self.assertTrue(
        test_support.lint_structural(strict_text, strict=True, baseline=2).ok
    )

    # Broken-rendering syntax errors are overridable under --baseline.
    syntax_text = 'Missing footnote [^1].\n'
    self.assertFalse(test_support.lint_structural(syntax_text, baseline=0).ok)
    self.assertTrue(test_support.lint_structural(syntax_text, baseline=1).ok)

    leak_text = 'Clean line with oaicite:999 leak.\n'
    self.assertFalse(test_support.lint_structural(leak_text, baseline=10).ok)

    with self.assertRaisesRegex(ValueError, '--baseline'):
      test_support.lint_structural('Clean.\n', baseline=-1)

  def test_style_as_info_downgrades_style_and_keeps_syntax_and_safety(self):
    md_doc = (
        'Curly \u201cquote\u201d and em\u2014dash plus `HTTP 403`.\n\n'
        'Footnote [^1] and duplicate [^1].\n\n'
        '[^1]: Definition.\n\n'
        'Raw math \\frac{1}{2}, inline $$x + y$$, and invisible\u200bspace.\n\n'
        '$$\n'
        'a = b\n'
        '$$\n\n'
        'Leak oaicite:42.\n'
    )
    result = test_support.lint_structural(
        md_doc, style_as_info=True, strict=True
    )
    self.assertFalse(result.ok)
    by_rule = {}
    for finding in result.findings:
      by_rule.setdefault(finding.rule, []).append(finding)
    self.assertEqual(
        [finding.severity for finding in by_rule['em-dash']], ['info']
    )
    self.assertEqual(
        [finding.severity for finding in by_rule['backticked-prose']], ['info']
    )
    self.assertEqual(
        [finding.severity for finding in by_rule['footnote-integrity']],
        ['error'],
    )
    self.assertEqual(
        [finding.severity for finding in by_rule['ai-citation-leak']],
        ['error'],
    )
    typo_sevs = {
        (finding.match, finding.severity) for finding in by_rule['typography']
    }
    self.assertIn(('\u201c', 'info'), typo_sevs)
    self.assertIn(('\\frac', 'error'), typo_sevs)
    self.assertIn(('$$x + y$$', 'error'), typo_sevs)
    self.assertIn(('$$', 'error'), typo_sevs)
    self.assertIn(('U+200B', 'error'), typo_sevs)

    style_only = 'Curly \u201cquote\u201d and em\u2014dash and `HTTP 403`.\n'
    soft_result = test_support.lint_structural(
        style_only, style_as_info=True, strict=True
    )
    self.assertTrue(soft_result.ok)
    self.assertTrue(soft_result.findings)
    self.assertTrue(
        all(finding.severity == 'info' for finding in soft_result.findings)
    )

  def test_style_as_info_distinguishes_details_and_cl_syntax(self):
    bug_style_only = (
        'Paragraph with `one` and `two` spans above fold.\n\n'
        '<details>\n\n'
        '<summary>Details</summary>\n\n'
        'Inside fold.\n\n'
        '</details>\n'
    )
    soft_bug = test_support.lint_structural(
        bug_style_only, profile='bug', style_as_info=True
    )
    self.assertTrue(soft_bug.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft_bug.findings],
        [('details-layer', 'info')],
    )

    bug_broken_tags = '<details><summary>Bad</summary>\nBody\n</details>\n'
    broken_bug = test_support.lint_structural(
        bug_broken_tags, profile='bug', style_as_info=True
    )
    self.assertFalse(broken_bug.ok)
    self.assertTrue(broken_bug.findings)
    self.assertTrue(
        all(finding.severity == 'error' for finding in broken_bug.findings)
    )

    cl_style_only = 'Add parser support.\n\nWhat?\n\nDetails.\n'
    soft_cl = test_support.lint_structural(
        cl_style_only, profile='cl-desc', style_as_info=True
    )
    self.assertTrue(soft_cl.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft_cl.findings],
        [('cl-hygiene', 'info'), ('cl-hygiene', 'info')],
    )

    cl_missing_md_tag = 'Add `code` support\n\nBody with `token`.\n'
    broken_cl = test_support.lint_structural(
        cl_missing_md_tag, profile='cl-desc', style_as_info=True
    )
    self.assertFalse(broken_cl.ok)
    self.assertEqual(
        [
            (
                finding.line,
                finding.rule,
                finding.severity,
                finding.syntax_error,
                finding.match,
            )
            for finding in broken_cl.findings
        ],
        [
            (1, 'cl-hygiene', 'error', True, 'MARKDOWN=true'),
            (1, 'cl-hygiene', 'info', False, '`'),
        ],
        msg=test_support.format_findings(broken_cl.findings),
    )

  def test_lint_options_direct_usage_for_lint_text_and_lint_files(self):
    opts = lint_prose.LintOptions(
        profile='human-doc',
        strict=True,
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
        config=test_support.base_config(),
        disabled_rules=('em-dash',),
        glossary_terms=('LAP',),
        include_stats=True,
    )
    self.assertIs(lint_prose.LintOptions, engine.LintOptions)
    self.assertIs(lint_prose.LintOptions, models.LintOptions)
    with self.assertRaisesRegex(
        dataclasses.FrozenInstanceError, 'cannot assign'
    ):
      setattr(opts, 'strict', False)

    text = 'Line — with LAP and `HTTP 403`.\n'
    text_result = lint_prose.lint_text(text, filename='note.md', options=opts)
    self.assertFalse(text_result.ok)
    self.assertEqual(
        [finding.rule for finding in text_result.findings],
        ['backticked-prose'],
        msg=test_support.format_findings(text_result.findings),
    )
    self.assertIsNotNone(text_result.stats)
    self.assertEqual(text_result.stats.warnings, 1)

    with tempfile.TemporaryDirectory() as tmp_dir:
      doc_path = os.path.join(tmp_dir, 'sample.md')
      with open(doc_path, 'w', encoding='utf-8') as file_obj:
        file_obj.write(text)
      file_result = lint_prose.lint_files([doc_path], options=opts)
      self.assertFalse(file_result.ok)
      self.assertEqual(
          [(finding.file, finding.rule) for finding in file_result.findings],
          [(doc_path, 'backticked-prose')],
          msg=test_support.format_findings(file_result.findings),
      )

  def test_lint_options_coerces_sequences_to_hashable_tuples(self):
    # Untyped alias: these cases pass runtime-legal but statically wrong types.
    make_options: Callable[..., Any] = lint_prose.LintOptions
    opts = make_options(
        disabled_rules=['em-dash'], glossary_terms=['LAP', 'terms.txt']
    )
    self.assertEqual(opts.disabled_rules, ('em-dash',))
    self.assertEqual(opts.glossary_terms, ('LAP', 'terms.txt'))
    self.assertEqual(
        hash(opts),
        hash(
            lint_prose.LintOptions(
                disabled_rules=('em-dash',),
                glossary_terms=('LAP', 'terms.txt'),
            )
        ),
    )
    with self.assertRaises(TypeError):
      make_options('human-doc')

  def test_lint_options_rejects_bare_string_and_non_string_items(self):
    cases = (
        ({'disabled_rules': 'em-dash'}, 'disabled_rules must be a sequence'),
        ({'glossary_terms': b'LAP'}, 'glossary_terms must be a sequence'),
        ({'disabled_rules': ('em-dash', 3)}, 'disabled_rules items must be'),
        ({'glossary_terms': {'LAP'}}, 'glossary_terms must be a tuple or list'),
    )
    make_options: Callable[..., Any] = lint_prose.LintOptions
    for kwargs, message in cases:
      with self.subTest(kwargs=kwargs):
        with self.assertRaisesRegex(ValueError, message):
          make_options(**kwargs)

  def test_lint_text_kwargs_coerce_lists_and_reject_bare_strings(self):
    control = lint_prose.lint_text(
        'Line — with dash.\n',
        config=test_support.base_config(),
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
    )
    self.assertEqual(
        [finding.rule for finding in control.findings], ['em-dash']
    )
    result = lint_prose.lint_text(
        'Line — with dash.\n',
        config=test_support.base_config(),
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
        disabled_rules=['em-dash'],
    )
    self.assertTrue(
        result.ok, msg=test_support.format_findings(result.findings)
    )
    with self.assertRaisesRegex(ValueError, 'glossary must be a sequence'):
      lint_prose.lint_text(
          'Clean.\n',
          config=test_support.base_config(),
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
          glossary='LAP',
      )

  def test_lint_options_rejects_conflicting_individual_kwargs(self):
    opts = lint_prose.LintOptions(
        config=test_support.base_config(),
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
    )
    with self.assertRaisesRegex(
        ValueError, 'Cannot specify both options and individual kwargs: strict'
    ):
      lint_prose.lint_text('Clean.\n', options=opts, strict=False)

    with self.assertRaisesRegex(
        ValueError,
        'Cannot specify both options and individual kwargs: '
        'glossary, overlay_dir',
    ):
      lint_prose.lint_text(
          'Clean.\n', options=opts, overlay_dir=None, glossary=()
      )

    with self.assertRaisesRegex(
        ValueError,
        'Cannot specify both options and individual kwargs: vale_timeout_s',
    ):
      lint_prose.lint_files(['-'], options=opts, vale_timeout_s=3.0)

  def test_lint_files_forwards_vale_timeout_s_via_kwarg_and_options(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      doc_path = os.path.join(tmp_dir, 'sample.md')
      with open(doc_path, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean prose.\n')
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      recorded_timeouts: list[object] = []

      def fake_run(cmd, **kwargs):
        recorded_timeouts.append(kwargs.get('timeout'))
        return subprocess.CompletedProcess(
            args=cmd, returncode=0, stdout='{}', stderr=''
        )

      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=fake_run
      ):
        kwarg_res = lint_prose.lint_files(
            [doc_path],
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
            vale_timeout_s=12.5,
        )
        opts = lint_prose.LintOptions(
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
            vale_timeout_s=7.25,
        )
        opts_res = lint_prose.lint_files([doc_path], options=opts)

      self.assertEqual(kwarg_res.backends, ('structural', 'vale'))
      self.assertEqual(opts_res.backends, ('structural', 'vale'))
      self.assertEqual(recorded_timeouts, [12.5, 7.25])


class CliAndFormattingTest(unittest.TestCase):

  def test_resolve_syntax_extensions_and_unknown_rejection(self):
    self.assertEqual(engine.resolve_syntax('notes.org'), 'org')
    self.assertEqual(
        engine.resolve_syntax('/repo/.git/COMMIT_EDITMSG'), 'commit'
    )
    self.assertEqual(engine.resolve_syntax('/tmp/a.jjdescription'), 'commit')
    self.assertEqual(engine.resolve_syntax('notes.org', 'markdown'), 'markdown')
    with self.assertRaisesRegex(ValueError, 'Unknown syntax'):
      engine.resolve_syntax('notes.org', 'rst')

  def test_cli_stdin_filename_syntax_and_no_required_footers(self):
    org_stdin = (
        '#+begin_comment\nSkipped — dash.\n#+end_comment\nReal — dash.\n'
    )
    org_outcome = test_support.run_cli(
        [
            '--no-vale',
            '--no-harper',
            '--format=json',
            '--stdin-filename=buffer.org',
            '-',
        ],
        stdin_text=org_stdin,
    )
    self.assertEqual(org_outcome.returncode, 1)
    payload = org_outcome.json()
    findings = payload['findings']
    self.assertIsInstance(findings, list)
    self.assertEqual(len(findings), 1)
    self.assertEqual(findings[0]['file'], 'buffer.org')
    self.assertEqual(findings[0]['line'], 4)

    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      os.makedirs(overlay_dir)
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as file_obj:
        json.dump({'required_final_footer_tags': ['TAG=ok']}, file_obj)
      sample = os.path.join(tmp_dir, 'sample.md')
      with open(sample, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean.\n')

      cl_outcome = test_support.run_cli(
          [
              '--profile=cl-desc',
              '--syntax=commit',
              '--no-required-footers',
              '--no-vale',
              '--no-harper',
              f'--overlay={overlay_dir}',
              '--format=json',
              '-',
          ],
          stdin_text='Update parser\n\nOk.\n',
      )
      self.assertEqual(cl_outcome.returncode, 0, msg=cl_outcome.stderr)
      self.assertTrue(cl_outcome.json()['ok'])

      for name, argv in (
          (
              'explicit_file',
              ['--stdin-filename=a.org', '--no-vale', '--no-harper', sample],
          ),
          (
              'multiple_inputs',
              [
                  '--stdin-filename=a.org',
                  '--no-vale',
                  '--no-harper',
                  '-',
                  sample,
              ],
          ),
          (
              'empty_name',
              ['--stdin-filename=', '--no-vale', '--no-harper', '-'],
          ),
      ):
        with self.subTest(case=name):
          bad_outcome = test_support.run_cli(argv)
          self.assertEqual(bad_outcome.returncode, 2)
          self.assertTrue(bad_outcome.stderr.strip())

  def test_strict_mode_flips_warning_only_ok_and_cli_exit_code(self):
    warning_doc = 'Status returned `HTTP 403` on retry.\n'
    non_strict = test_support.lint_structural(warning_doc, strict=False)
    strict_res = test_support.lint_structural(warning_doc, strict=True)
    self.assertTrue(non_strict.ok)
    self.assertFalse(strict_res.ok)
    self.assertEqual(
        [finding.severity for finding in strict_res.findings], ['warning']
    )

    with tempfile.TemporaryDirectory() as tmp_dir:
      sample = os.path.join(tmp_dir, 'warn.md')
      with open(sample, 'w', encoding='utf-8') as file_obj:
        file_obj.write(warning_doc)
      default_outcome = test_support.run_cli(
          ['--no-vale', '--no-harper', '--format=json', sample]
      )
      strict_outcome = test_support.run_cli(
          ['--no-vale', '--no-harper', '--strict', '--format=json', sample]
      )
      self.assertEqual(default_outcome.returncode, 0)
      self.assertTrue(default_outcome.json()['ok'])
      self.assertEqual(strict_outcome.returncode, 1)
      self.assertFalse(strict_outcome.json()['ok'])

  def test_cli_main_returns_exit_code_2_on_usage_and_config_errors(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      bad_overlay = os.path.join(tmp_dir, 'bad_overlay')
      os.makedirs(bad_overlay)
      with open(
          os.path.join(bad_overlay, 'overlay.json'), 'w', encoding='utf-8'
      ) as file_obj:
        file_obj.write('{invalid json')

      sample = os.path.join(tmp_dir, 'clean.md')
      with open(sample, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean prose.\n')

      exit_2_cases = (
          ('unknown_flag', ['--unknown-flag']),
          ('missing_file', [os.path.join(tmp_dir, 'missing.md')]),
          ('missing_overlay', ['--overlay=/nonexistent/overlay', sample]),
          (
              'invalid_config',
              [f'--overlay={bad_overlay}', '--no-vale', '--no-harper', sample],
          ),
      )
      for name, argv in exit_2_cases:
        with self.subTest(case=name):
          outcome = test_support.run_cli(argv)
          self.assertEqual(outcome.returncode, 2)
          self.assertTrue(outcome.stderr.strip())

  def test_cli_main_separates_missing_vale_diagnostics_onto_stderr(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      sample = os.path.join(tmp_dir, 'clean.md')
      with open(sample, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean prose.\n')

      with mock.patch.object(
          vale, 'resolve_vale_binary', autospec=True, return_value=None
      ):
        missing = test_support.run_cli(['--no-harper', '--format=json', sample])
      self.assertEqual(missing.returncode, 0)
      self.assertEqual(
          missing.json()['skipped_backends'], {'vale': 'binary_not_found'}
      )
      self.assertIn('skipped vale (binary_not_found)', missing.stderr)

      bad_override = os.path.join(tmp_dir, 'missing-vale')
      with mock.patch.dict(
          os.environ, {'LINT_PROSE_VALE_BIN': bad_override}, clear=False
      ):
        override = test_support.run_cli(
            ['--no-harper', '--format=json', sample]
        )
      self.assertEqual(override.returncode, 0)
      self.assertEqual(
          override.json()['skipped_backends'], {'vale': 'binary_not_found'}
      )
      self.assertIn(
          f'skipped vale (binary_not_found; LINT_PROSE_VALE_BIN={bad_override}'
          ' is not an executable file)',
          override.stderr,
      )

      with mock.patch.dict(
          os.environ, {'LINT_PROSE_VALE_BIN': 'vale'}, clear=False
      ):
        bare = test_support.run_cli(['--no-harper', '--format=json', sample])
      self.assertEqual(bare.returncode, 0)
      self.assertEqual(
          bare.json()['skipped_backends'], {'vale': 'binary_not_found'}
      )
      self.assertIn(
          'skipped vale (binary_not_found; LINT_PROSE_VALE_BIN=vale is not an'
          ' executable file)',
          bare.stderr,
      )

  def test_format_result_text_and_json_multi_file(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      file_a = os.path.join(tmp_dir, 'a.md')
      file_b = os.path.join(tmp_dir, 'b.md')
      with open(file_a, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Line — one.\n')
      with open(file_b, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Status `HTTP 403` here.\n')

      result = lint_prose.lint_files(
          [file_b, file_a],
          config=test_support.base_config(),
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
      )
      self.assertFalse(result.ok)
      self.assertEqual(
          [finding.file for finding in result.findings], [file_a, file_b]
      )

      rendered = lint_prose.format_result_text(result)
      self.assertIn(f'{file_a}:1:6: ERROR [em-dash] (structural)', rendered)
      self.assertIn('  fix: ', rendered)
      self.assertIn(f'{file_b}:1:8: WARNING [backticked-prose]', rendered)

      payload = json.loads(lint_prose.format_result_json(result))
      self.assertEqual(payload['version'], '1')
      self.assertEqual(
          payload['counts'], {'errors': 1, 'warnings': 1, 'info': 0}
      )

    clean_res = test_support.lint_structural('Clean.\n')
    self.assertEqual(lint_prose.format_result_text(clean_res), '')

  def test_cli_main_ergonomic_flags_and_exit_code_2_errors(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      doc_path = os.path.join(tmp_dir, 'sample.md')
      with open(doc_path, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Line — dash and `HTTP 403`.\n')
      glossary_path = os.path.join(tmp_dir, 'glossary.txt')
      with open(glossary_path, 'w', encoding='utf-8') as file_obj:
        file_obj.write('AcmeTool\n')

      base_args = [
          '--no-vale',
          '--no-harper',
          f'--overlay={tmp_dir}',
          doc_path,
      ]
      for label, extra_args, want_rc in (
          ('disable-all', ['--disable=em-dash,backticked-prose'], 0),
          ('style-as-info', ['--style-as-info', '--strict'], 0),
          ('glossary-file', [f'--glossary={glossary_path}', '--baseline=2'], 0),
          ('bad-baseline', ['--baseline=-1'], 2),
          ('empty-disable', ['--disable='], 2),
          ('missing-glossary', [f'--glossary={tmp_dir}/missing.txt'], 2),
      ):
        with self.subTest(case=label):
          outcome = test_support.run_cli([*extra_args, *base_args])
          self.assertEqual(
              outcome.returncode, want_rc, msg=f'stderr={outcome.stderr!r}'
          )


class GenericGoldenCorpusTest(unittest.TestCase):

  def test_generic_golden_corpus_structural_precision_and_recall(self):
    manifest_path = os.path.join(
        config.resolve_base_dir(), 'testdata', 'manifest.json'
    )
    test_support.run_corpus_manifest(
        self, manifest_path, backend_mode='structural'
    )


if __name__ == '__main__':
  unittest.main()
