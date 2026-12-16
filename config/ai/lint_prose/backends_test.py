"""Pure-stdlib unit tests for Vale and Harper backend adapters."""

from collections.abc import Iterator, Sequence
import contextlib
import json
import os
import re
import shlex
import subprocess
import tempfile
import textwrap
from typing import TypeAlias
import unittest
from unittest import mock

from . import config
from . import harper
from . import lint_prose
from . import mask_inline
from . import mask_org
from . import models
from . import rules_cl
from . import test_support
from . import vale

_SubprocessOutcome: TypeAlias = subprocess.CompletedProcess[str] | BaseException


class _ValeRecorder:
  """Records Vale `subprocess.run` invocations and replays explicit outcomes."""

  def __init__(
      self,
      outcomes: Sequence[_SubprocessOutcome] = (),
      *,
      default_stdout: str = '{}',
      read_ini: bool = True,
  ) -> None:
    self._outcomes = list(outcomes)
    self._default_stdout = default_stdout
    self._read_ini = read_ini
    self.cmds: list[list[str]] = []
    self.envs: list[dict[str, str]] = []
    self.stdin_texts: list[str] = []
    self.ini_texts: list[str] = []

  def __call__(
      self, cmd: Sequence[str], **kwargs: object
  ) -> subprocess.CompletedProcess[str]:
    argv = list(cmd)
    self.cmds.append(argv)
    raw_env = kwargs.get('env')
    self.envs.append(dict(raw_env) if isinstance(raw_env, dict) else {})
    self.stdin_texts.append(str(kwargs.get('input', '')))
    config_flag = next(
        (arg for arg in argv if arg.startswith('--config=')), None
    )
    if self._read_ini and config_flag is not None:
      ini_path = config_flag.split('=', 1)[1]
      if not os.path.isfile(ini_path):
        raise AssertionError(f'Missing staged Vale config: {ini_path}')
      with open(ini_path, encoding='utf-8') as ini_file:
        self.ini_texts.append(ini_file.read())
    if self._outcomes:
      outcome = self._outcomes.pop(0)
      if isinstance(outcome, BaseException):
        raise outcome
      return outcome
    return subprocess.CompletedProcess(
        args=argv, returncode=0, stdout=self._default_stdout, stderr=''
    )

  @contextlib.contextmanager
  def patch(self) -> Iterator[None]:
    with mock.patch.object(subprocess, 'run', autospec=True, side_effect=self):
      yield


class _HarperRecorder:
  """Records Harper `subprocess.run` invocations and staged artifacts."""

  def __init__(
      self,
      response: _SubprocessOutcome | None = None,
  ) -> None:
    self._response = response
    self.cmds: list[list[str]] = []
    self.user_dicts: list[list[str]] = []
    self.file_dict_is_dirs: list[bool] = []
    self.file_dict_entries: list[list[str] | None] = []
    self.staged_contents: list[dict[str, str]] = []

  def __call__(
      self, cmd: Sequence[str], **_kwargs: object
  ) -> subprocess.CompletedProcess[str]:
    argv = list(cmd)
    args = argv[1:]
    user_dict_words: list[str] = []
    file_dict_is_dir = False
    file_dict_entries: list[str] | None = None
    staged: dict[str, str] = {}
    idx = 0
    while idx < len(args):
      arg = args[idx]
      if arg == '--user-dict-path' and idx + 1 < len(args):
        dict_path = args[idx + 1]
        if not os.path.isfile(dict_path):
          raise AssertionError(f'Missing staged user dictionary: {dict_path}')
        with open(dict_path, encoding='utf-8') as dict_file:
          user_dict_words = dict_file.read().splitlines()
        idx += 2
      elif arg == '--file-dict-path' and idx + 1 < len(args):
        fdir = args[idx + 1]
        file_dict_is_dir = os.path.isdir(fdir)
        file_dict_entries = (
            sorted(os.listdir(fdir)) if file_dict_is_dir else None
        )
        idx += 2
      elif arg in ('--format', '--dialect', '--ignore'):
        idx += 2
      elif arg.startswith('-') or arg == 'lint':
        idx += 1
      else:
        if not os.path.isfile(arg):
          raise AssertionError(f'Missing staged Harper input: {arg}')
        with open(arg, encoding='utf-8') as staged_file:
          staged[os.path.basename(arg)] = staged_file.read()
        idx += 1
    self.cmds.append(argv)
    self.user_dicts.append(user_dict_words)
    self.file_dict_is_dirs.append(file_dict_is_dir)
    self.file_dict_entries.append(file_dict_entries)
    self.staged_contents.append(staged)
    if isinstance(self._response, BaseException):
      raise self._response
    if self._response is not None:
      return self._response
    return subprocess.CompletedProcess(
        args=argv, returncode=0, stdout='[]', stderr=''
    )

  @contextlib.contextmanager
  def patch(self) -> Iterator[None]:
    with mock.patch.object(subprocess, 'run', autospec=True, side_effect=self):
      yield


class ValeBackendTest(unittest.TestCase):

  def test_render_vale_ini_with_vocab_and_disabled_rules(self):
    ini = vale.render_vale_ini(
        enabled_styles=('cashpw', 'work'),
        vocab_names=('work',),
        disabled_rules=('cashpw.Slop', 'cashpw.Headings'),
    )
    self.assertEqual(
        ini,
        textwrap.dedent("""\
            StylesPath = styles
            MinAlertLevel = suggestion
            Vocab = work

            [*]
            BasedOnStyles = cashpw, work
            cashpw.Slop = NO
            cashpw.Headings = NO
        """),
    )

  def test_render_vale_ini_without_vocab(self):
    ini = vale.render_vale_ini(
        enabled_styles=('cashpw',),
        vocab_names=(),
        disabled_rules=('cashpw.Headings',),
    )
    self.assertNotIn('Vocab =', ini)
    self.assertIn('BasedOnStyles = cashpw\n', ini)

  def test_lint_text_threads_overlay_vale_bin_names(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      home_dir = os.path.join(tmp_dir, 'home')
      path_dir = os.path.join(tmp_dir, 'path_bin')
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      os.makedirs(home_dir)
      os.makedirs(path_dir)
      os.makedirs(overlay_dir)
      fallback_bin = test_support.make_exec_stub(path_dir, 'alt-vale')
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as overlay_file:
        json.dump({'vale_bin_names': ['alt-vale']}, overlay_file)

      recorder = _ValeRecorder()
      with (
          mock.patch.dict(
              os.environ, {'HOME': home_dir, 'PATH': path_dir}, clear=True
          ),
          recorder.patch(),
      ):
        result = lint_prose.lint_text(
            'Clean sentence.\n',
            overlay_dir=overlay_dir,
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
        )
      self.assertEqual(result.backends, ('structural', 'vale'))
      self.assertEqual([cmd[0] for cmd in recorder.cmds], [fallback_bin])

  def test_parse_vale_json_normalizes_alerts_and_edge_cases(self):
    payload = json.dumps({
        'stdin.md': [{
            'Line': 2,
            'Span': [4, 11],
            'Check': 'cashpw.Slop',
            'Severity': 'suggestion',
            'Match': 'utilize',
            'Message': "Use 'use'.",
            'Action': {'Name': 'replace', 'Params': ['use']},
        }]
    })
    parsed = vale.parse_vale_json(payload, 'doc.md')
    self.assertIsNotNone(parsed)
    self.assertEqual(len(parsed), 1)
    self.assertEqual(parsed[0].file, 'doc.md')
    self.assertEqual(parsed[0].line, 2)
    self.assertEqual(parsed[0].col, 4)
    self.assertEqual(parsed[0].severity, 'info')
    self.assertEqual(parsed[0].fix, "Consider 'use'.")
    self.assertEqual(vale.parse_vale_json('   \n', 'doc.md'), ())
    self.assertIsNone(vale.parse_vale_json('{broken', 'doc.md'))
    self.assertIsNone(vale.parse_vale_json('[]', 'doc.md'))

  def test_build_vale_env_strips_override_vars(self):
    env = vale.build_vale_env({
        'PATH': '/usr/bin',
        'VALE_CONFIG_PATH': '/hostile/.vale.ini',
        'VALE_STYLES_PATH': '/hostile/styles',
    })
    self.assertEqual(env, {'PATH': '/usr/bin'})

  def test_prepare_vale_input_blanks_cl_footers_and_details(self):
    cl_text = (
        'Title\n\n'
        'Body sentence.\n\n'
        '<details>\n\n'
        '<summary>Logs</summary>\n\n'
        'Inside details.\n\n'
        '</details>\n\n'
        'TRAILER: kept out\n'
        'TAG=ok\n'
    )
    doc = lint_prose.mask_markdown(cl_text)
    spans = rules_cl.locate_cl_trailers_and_footers(
        doc.source_lines, ('TRAILER:',)
    )
    prepared = vale.prepare_vale_input(doc, cl_footer_spans=spans)
    lines = prepared.split('\n')
    self.assertEqual(len(lines), 14)
    self.assertEqual(lines[0], 'Title')
    self.assertEqual(lines[2], 'Body sentence.')
    self.assertEqual(lines[8], '')
    self.assertEqual(lines[12], '')
    self.assertEqual(lines[13], '')
    self.assertEqual(vale.prepare_vale_input(doc), cl_text)

  def test_prepare_vale_input_blanks_markdown_yaml_frontmatter(self):
    md_text = (
        '---\n'
        'title: Frontmatter leverage UNKN\n'
        '---\n'
        '\n'
        'Body prose stays intact.\n'
        '```text\n'
        'fenced code\n'
        '```\n'
    )
    doc = lint_prose.mask_markdown(md_text, filename='doc.md')
    prepared = vale.prepare_vale_input(doc, cl_footer_spans=None)
    lines = prepared.splitlines()
    self.assertEqual(len(lines), len(doc.source_lines))
    self.assertEqual(lines[:4], ['', '', '', ''])
    self.assertEqual(lines[4], 'Body prose stays intact.')
    self.assertEqual(lines[5:], ['```text', 'fenced code', '```'])

  def test_vale_batch_selects_ext_and_passes_blanked_org_input(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      recorder = _ValeRecorder()
      with recorder.patch():
        lint_prose.lint_text(
            '#+begin_comment\nHidden.\n#+end_comment\nVisible.\n',
            filename='note.org',
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
        )
        lint_prose.lint_text(
            'Subject: Hidden\n--text follows this line--\nBody.\n',
            filename='*unsent mail*',
            syntax='email',
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
        )
      self.assertEqual(len(recorder.cmds), 2)
      self.assertIn('--ext=.org', recorder.cmds[0])
      self.assertEqual(recorder.stdin_texts[0], '\n\n\nVisible.')
      self.assertIn('--ext=.md', recorder.cmds[1])
      self.assertEqual(recorder.stdin_texts[1], '\n\nBody.')

  def test_lint_files_stages_one_vale_workspace_across_batch(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      file_a = os.path.join(tmp_dir, 'a.md')
      file_b = os.path.join(tmp_dir, 'b.md')
      with open(file_a, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean A.\n')
      with open(file_b, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean B.\n')

      recorder = _ValeRecorder()
      with (
          mock.patch.dict(
              os.environ,
              {
                  'VALE_CONFIG_PATH': '/hostile/.vale.ini',
                  'VALE_STYLES_PATH': '/hostile/styles',
              },
          ),
          recorder.patch(),
      ):
        result = lint_prose.lint_files(
            [file_a, file_b],
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
        )

      self.assertEqual(result.backends, ('structural', 'vale'))
      self.assertEqual(len(recorder.cmds), 2)
      seen_configs = [
          next(arg for arg in cmd if arg.startswith('--config='))
          for cmd in recorder.cmds
      ]
      self.assertEqual(seen_configs[0], seen_configs[1])
      for cmd, env in zip(recorder.cmds, recorder.envs, strict=True):
        self.assertIn('--no-global', cmd)
        self.assertIn('--no-exit', cmd)
        self.assertIn('--ext=.md', cmd)
        self.assertIn('--output=JSON', cmd)
        self.assertNotIn('VALE_CONFIG_PATH', env)
        self.assertNotIn('VALE_STYLES_PATH', env)

  def test_vale_timeout_and_error_outcomes_preserve_diagnostics(self):
    session = vale.ValeSession(
        vale_bin='/fake/vale', ini_path='/fake/.vale.ini', env={}
    )
    cases: tuple[tuple[str, _SubprocessOutcome, str, str, bool], ...] = (
        (
            'timeout',
            subprocess.TimeoutExpired(cmd=['/fake/vale'], timeout=1.0),
            'timeout',
            'timed out',
            False,
        ),
        (
            'nonzero_exit',
            subprocess.CompletedProcess(
                args=['/fake/vale'],
                returncode=2,
                stdout='',
                stderr='bad config',
            ),
            'execution_error',
            'bad config',
            True,
        ),
        (
            'os_error',
            OSError('exec format error'),
            'execution_error',
            'exec format error',
            False,
        ),
        (
            'invalid_json',
            subprocess.CompletedProcess(
                args=['/fake/vale'], returncode=0, stdout='{broken', stderr=''
            ),
            'invalid_json',
            'invalid JSON',
            False,
        ),
    )
    for name, response, want_reason, want_detail, exact in cases:
      with self.subTest(case=name):
        recorder = _ValeRecorder([response], read_ini=False)
        with recorder.patch():
          outcome = vale.run_vale_with_session(
              session,
              text='Hi.\n',
              filename='a.md',
              extension='.md',
              timeout_s=1.0,
          )
        self.assertEqual(outcome.skip_reason, want_reason)
        if exact:
          self.assertEqual(outcome.detail, want_detail)
        else:
          self.assertIn(want_detail, outcome.detail)

  def test_vale_batch_preserves_details_and_breaks_on_execution_error(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      paths = [os.path.join(tmp_dir, name) for name in ('a.md', 'b.md', 'c.md')]
      for path in paths:
        with open(path, 'w', encoding='utf-8') as file_obj:
          file_obj.write('Clean prose.\n')

      partial_recorder = _ValeRecorder([
          subprocess.TimeoutExpired(cmd=[fake_vale], timeout=1.0),
          subprocess.CompletedProcess(
              args=[fake_vale], returncode=0, stdout='{not json', stderr=''
          ),
          subprocess.CompletedProcess(
              args=[fake_vale], returncode=0, stdout='{}', stderr=''
          ),
      ])
      with partial_recorder.patch():
        partial_res = lint_prose.lint_files(
            paths,
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
        )
      self.assertEqual(len(partial_recorder.cmds), 3)
      self.assertEqual(partial_res.backends, ('structural', 'vale'))
      vale_skip = partial_res.skipped_backends['vale']
      self.assertIn(f'timeout: {paths[0]}:', vale_skip)
      self.assertIn('timed out', vale_skip)
      self.assertIn(f'invalid_json: {paths[1]}:', vale_skip)

      exec_err_recorder = _ValeRecorder([
          subprocess.CompletedProcess(
              args=[fake_vale], returncode=2, stdout='', stderr='invalid style'
          )
      ])
      with exec_err_recorder.patch():
        err_res = lint_prose.lint_files(
            paths,
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            use_user_glossary=False,
            vale_bin=fake_vale,
        )
      self.assertEqual(len(exec_err_recorder.cmds), 1)
      self.assertEqual(err_res.backends, ('structural',))
      self.assertEqual(
          err_res.skipped_backends['vale'],
          f'execution_error: {paths[0]}: invalid style',
      )

  def test_missing_vale_binary_and_styles_degrade_gracefully(self):
    res_missing_bin = lint_prose.lint_text(
        'Clean sentence.\n',
        config=test_support.base_config(),
        use_vale=True,
        use_harper=False,
        use_user_glossary=False,
        vale_bin='/nonexistent/vale',
    )
    self.assertEqual(res_missing_bin.backends, ('structural',))
    self.assertEqual(
        dict(res_missing_bin.skipped_backends), {'vale': 'binary_not_found'}
    )
    self.assertIn(
        '/nonexistent/vale',
        res_missing_bin.skipped_backend_details['vale'],
    )
    self.assertTrue(res_missing_bin.ok)

    with vale.stage_vale_workspace(
        base_dir=config.resolve_base_dir(),
        overlay_dir=None,
        disabled_rules=(),
        vale_bin='/nonexistent/vale',
    ) as staged_missing_bin:
      self.assertEqual(staged_missing_bin, 'binary_not_found')

    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      with mock.patch.object(
          vale, 'resolve_base_styles_dir', autospec=True, return_value=None
      ):
        with vale.stage_vale_workspace(
            base_dir=tmp_dir,
            overlay_dir=None,
            disabled_rules=(),
            vale_bin=fake_vale,
        ) as staged_missing_styles:
          self.assertEqual(staged_missing_styles, 'styles_not_found')

  def test_vale_staging_writes_escaped_glossary_vocab(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      with vale.stage_vale_workspace(
          base_dir=config.resolve_base_dir(),
          overlay_dir=None,
          disabled_rules=(),
          glossary_terms=('C++', 'Acme.Tool', 'LAP'),
          vale_bin=fake_vale,
      ) as session:
        self.assertIsInstance(session, vale.ValeSession)
        with open(session.ini_path, encoding='utf-8') as ini_obj:
          ini_text = ini_obj.read()
        self.assertIn('Vocab = glossary', ini_text)
        accept_path = os.path.join(
            os.path.dirname(session.ini_path),
            'styles',
            'config',
            'vocabularies',
            'glossary',
            'accept.txt',
        )
        with open(accept_path, encoding='utf-8') as acc_obj:
          self.assertEqual(
              acc_obj.read().splitlines(),
              ['Acme\\.Tool', 'C\\+\\+', 'LAP'],
          )

  def test_vale_staging_avoids_overlay_glossary_vocab_name_collisions(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      # Existing `glossary` vocab falls back to `lint_prose_glossary`.
      overlay_one = os.path.join(tmp_dir, 'overlay_one')
      vocab_one = os.path.join(overlay_one, 'vale_styles', 'vocab', 'glossary')
      os.makedirs(vocab_one)
      orig_one = os.path.join(vocab_one, 'accept.txt')
      with open(orig_one, 'w', encoding='utf-8') as file_obj:
        file_obj.write('OriginalOne\n')
      with vale.stage_vale_workspace(
          base_dir=config.resolve_base_dir(),
          overlay_dir=overlay_one,
          disabled_rules=(),
          glossary_terms=('LAP',),
          vale_bin=fake_vale,
      ) as session:
        self.assertIsInstance(session, vale.ValeSession)
        with open(session.ini_path, encoding='utf-8') as ini_obj:
          ini_text = ini_obj.read()
        self.assertIn('Vocab = glossary, lint_prose_glossary', ini_text)
        staged = os.path.join(
            os.path.dirname(session.ini_path),
            'styles',
            'config',
            'vocabularies',
            'lint_prose_glossary',
            'accept.txt',
        )
        self.assertTrue(os.path.isfile(staged))
      with open(orig_one, encoding='utf-8') as file_obj:
        self.assertEqual(file_obj.read(), 'OriginalOne\n')

      # Both `glossary` and `lint_prose_glossary` present -> numbered suffix
      # without overwriting either symlinked caller file.
      vocab_two = os.path.join(
          overlay_one, 'vale_styles', 'vocab', 'lint_prose_glossary'
      )
      os.makedirs(vocab_two)
      orig_two = os.path.join(vocab_two, 'accept.txt')
      with open(orig_two, 'w', encoding='utf-8') as file_obj:
        file_obj.write('OriginalTwo\n')
      with vale.stage_vale_workspace(
          base_dir=config.resolve_base_dir(),
          overlay_dir=overlay_one,
          disabled_rules=(),
          glossary_terms=('MTR',),
          vale_bin=fake_vale,
      ) as session:
        self.assertIsInstance(session, vale.ValeSession)
        with open(session.ini_path, encoding='utf-8') as ini_obj:
          ini_text = ini_obj.read()
        self.assertIn(
            'Vocab = glossary, lint_prose_glossary, lint_prose_glossary_2',
            ini_text,
        )
      with open(orig_two, encoding='utf-8') as file_obj:
        self.assertEqual(file_obj.read(), 'OriginalTwo\n')

  def test_vale_disabled_rules_and_style_as_info_with_stubbed_subprocess(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      fake_alerts = json.dumps({
          'stdin.md': [
              {
                  'Check': 'cashpw.Slop',
                  'Severity': 'error',
                  'Line': 1,
                  'Span': [1, 8],
                  'Match': 'leverage',
                  'Message': 'Avoid hype verb.',
              },
              {
                  'Check': 'cashpw.Weasel',
                  'Severity': 'warning',
                  'Line': 1,
                  'Span': [10, 16],
                  'Match': 'various',
                  'Message': 'Be specific.',
              },
          ]
      })
      recorder = _ValeRecorder(default_stdout=fake_alerts)
      with recorder.patch():
        res_disabled = lint_prose.lint_text(
            'Leverage various tools\n',
            profile='cl-desc',
            require_footers=False,
            config=test_support.base_config(),
            use_vale=True,
            use_harper=False,
            vale_bin=fake_vale,
            use_user_glossary=False,
            disabled_rules=(
                'cashpw.Slop',
                'CASHPW.HEADINGS',
                'em-dash',
            ),
            style_as_info=True,
        )
      self.assertEqual(len(recorder.ini_texts), 1)
      ini_text = recorder.ini_texts[0]
      self.assertIn('cashpw.Slop = NO', ini_text)
      self.assertEqual(ini_text.lower().count('cashpw.headings = no'), 1)
      self.assertNotIn('em-dash = NO', ini_text)
      self.assertEqual(
          [
              (finding.rule, finding.severity)
              for finding in res_disabled.findings
          ],
          [('cashpw.Weasel', 'info')],
      )
      self.assertTrue(res_disabled.ok)

  def test_vale_executes_unmocked_posix_shell_stub(self):
    payload = json.dumps({
        'stdin.md': [{
            'Line': 1,
            'Span': [4, 11],
            'Check': 'cashpw.Slop',
            'Severity': 'warning',
            'Match': 'utilize',
            'Message': "Use 'use'.",
            'Action': {'Name': 'replace', 'Params': ['use']},
        }]
    })
    with tempfile.TemporaryDirectory() as tmp_dir:
      stub_vale = test_support.make_exec_stub(
          tmp_dir,
          'vale',
          body=(
              '#!/bin/sh\ncat >/dev/null\n'
              f"printf '%s\\n' {shlex.quote(payload)}\n"
          ),
      )
      result = lint_prose.lint_text(
          'We utilize plain tools.\n',
          filename='sample.md',
          config=test_support.base_config(),
          use_vale=True,
          use_harper=False,
          use_user_glossary=False,
          vale_bin=stub_vale,
      )
    self.assertEqual(result.backends, ('structural', 'vale'))
    self.assertEqual(dict(result.skipped_backends), {})
    self.assertEqual(
        [
            (
                finding.line,
                finding.col,
                finding.rule,
                finding.severity,
                finding.backend,
                finding.match,
            )
            for finding in result.findings
        ],
        [(1, 4, 'cashpw.Slop', 'warning', 'vale', 'utilize')],
        msg=test_support.format_findings(result.findings),
    )
    self.assertEqual(
        [finding.message for finding in result.findings], ["Use 'use'."]
    )


class HarperBackendTest(unittest.TestCase):

  def test_lint_text_threads_overlay_harper_bin_names(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      home_dir = os.path.join(tmp_dir, 'home')
      path_dir = os.path.join(tmp_dir, 'path_bin')
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      os.makedirs(home_dir)
      os.makedirs(path_dir)
      os.makedirs(overlay_dir)
      fallback_bin = test_support.make_exec_stub(path_dir, 'alt-harper')
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as overlay_file:
        json.dump({'harper_bin_names': ['alt-harper']}, overlay_file)

      recorder = _HarperRecorder(
          subprocess.CompletedProcess(
              args=[fallback_bin],
              returncode=0,
              stdout='[{"file": "0000.md", "lints": []}]',
              stderr='',
          )
      )
      with (
          mock.patch.dict(
              os.environ, {'HOME': home_dir, 'PATH': path_dir}, clear=True
          ),
          recorder.patch(),
      ):
        result = lint_prose.lint_text(
            'Clean sentence.\n',
            overlay_dir=overlay_dir,
            use_vale=False,
            use_harper=True,
            use_user_glossary=False,
        )
      self.assertEqual(result.backends, ('structural', 'harper'))
      self.assertEqual([cmd[0] for cmd in recorder.cmds], [fallback_bin])

  def test_build_dictionary_words_filters_re2_and_expands_inflections(self):
    words = harper.build_dictionary_words([
        '# Comment line',
        '',
        '   ',
        'AcmeTool',
        'Cloud Service',
        '(?i)casefree',
        'bar(s)?',
        r'foo\.bar',
        'a+b',
        'a*b',
        'a[0]',
        'a|b',
        '^start',
        'end$',
        'brace{2}',
        'foo-bar',
        "don't",
        'AST',
        'RPC',
        'IO',
        'A',
        'AST',
        'Acme3',
        'Zephyr',
        'Kubernetes',
    ])
    self.assertEqual(
        words,
        (
            'AcmeTool',
            "AcmeTool's",
            'AcmeTools',
            'foo-bar',
            "foo-bar's",
            'foo-bars',
            "don't",
            'AST',
            'ASTs',
            'RPC',
            'RPCs',
            'IO',
            'IOs',
            'A',
            'Acme3',
            'Zephyr',
            "Zephyr's",
            'Zephyrs',
            'Kubernetes',
        ),
    )
    self.assertNotIn('zephyr', words)

  def test_prepare_harper_input_markdown_cl_and_mask_patterns(self):
    md_text = (
        '---\n'
        'title: Frontmatter teh\n'
        '---\n\n'
        '```python\n'
        'teh_code = 1\n'
        '```\n\n'
        '<!-- lint-prose: disable -->\n'
        '<!-- lead --> Real teh typo.\n'
        'See `short/in-code`, [doc](https://ex.org/short/url), '
        'https://ex.org/short/bare, and short/my-slug plus `t`short/adj.\n'
        '<details>\n\n'
        '<summary>Logs</summary>\n\n'
        'Inside details teh.\n\n'
        '</details>\n'
        'TRAILER: kept out\n'
        'TAG=ok\n'
    )
    doc = lint_prose.mask_markdown(md_text)
    spans = rules_cl.locate_cl_trailers_and_footers(
        doc.source_lines, ('TRAILER:',)
    )
    patterns = (re.compile(r'(?<![/\w.])short/[A-Za-z0-9._-]+'),)
    prepared = harper.prepare_harper_input(
        doc, cl_footer_spans=spans, mask_patterns=patterns
    )
    lines = prepared.split('\n')
    self.assertEqual(len(lines), len(doc.source_lines))
    for idx in (0, 1, 2, 4, 5, 6, 8, 11, 13, 15, 17, 18, 19):
      self.assertEqual(lines[idx], '', msg=f'line {idx + 1}')

    # Leading HTML comment does not create 4+ leading spaces; keeps columns.
    self.assertEqual(len(lines[9]), len(doc.source_lines[9]))
    self.assertTrue(lines[9].startswith('`'))
    self.assertEqual(lines[9].index('teh'), doc.source_lines[9].index('teh'))

    # Mask pattern masks bare shortlink as backtick span and preserves code/URL.
    self.assertEqual(len(lines[10]), len(doc.source_lines[10]))
    self.assertIn('`short/in-code`', lines[10])
    self.assertIn('[doc](https://ex.org/short/url)', lines[10])
    self.assertIn('https://ex.org/short/bare', lines[10])
    self.assertNotIn('short/my-slug', lines[10])
    self.assertIn('`           `', lines[10])
    self.assertNotIn('short/adj', lines[10])
    # Adjacent to an existing backtick masks with spaces instead of double tick.
    self.assertNotIn('`t``', lines[10])

  def test_prepare_harper_input_org_projection_preserves_lines_and_cols(self):
    org_text = (
        ':PROPERTIES:\n'
        ':ID: abc-123\n'
        ':END:\n'
        '#+TITLE: My teh title\n'
        '#+SUBTITLE: Sub teh title\n'
        '#+DESCRIPTION: Desc teh with short/cap-ref\n'
        '#+CAPTION: Cap teh text\n'
        '#+AUTHOR: Jane\n'
        '#+BEGIN_SRC python\n'
        'teh_var = 1\n'
        '#+END_SRC\n'
        '#+BEGIN_QUOTE\n'
        'Quoted teh text.\n'
        '#+END_QUOTE\n'
        '* Hidden :noexport:\n'
        'Noexport teh text.\n'
        '* TODO [#A] Heading teh with =code`tick= :work:tag:\n'
        '# Comment teh line\n'
        'See [[id:abc-def][teh =sym= link]] and [[https://ex.org/bare]].\n'
        'Check ~code~ and [cite:@smith2024] and [fn:1] and src_py{x} and '
        'short/body-ref.\n'
        '| Col | Val |\n'
        '|-----+-----|\n'
        '| teh | val |\n'
        '-----\n'
    )
    doc = mask_org.mask_org(org_text, filename='notes.org')
    patterns = (re.compile(r'(?<![/\w.])short/[A-Za-z0-9._-]+'),)
    prepared = harper.prepare_harper_input(doc, mask_patterns=patterns)
    lines = prepared.split('\n')
    self.assertEqual(len(lines), len(doc.source_lines))
    for idx, (src, prep) in enumerate(
        zip(doc.source_lines, lines, strict=True), start=1
    ):
      if prep:
        self.assertEqual(len(prep), len(src), msg=f'line {idx}: {prep!r}')

    for blank_idx in (0, 1, 2, 7, 8, 9, 10, 11, 12, 13, 14, 15, 17, 23):
      self.assertEqual(lines[blank_idx], '', msg=f'line {blank_idx + 1}')
    self.assertEqual(lines[21], '|-----|-----|')

    for title_idx in (3, 4, 5, 6, 16):
      self.assertTrue(lines[title_idx].startswith('# '))
      self.assertEqual(
          lines[title_idx].index('teh'),
          doc.source_lines[title_idx].index('teh'),
          msg=f'line {title_idx + 1}',
      )
    self.assertNotIn('short/cap-ref', lines[5])
    self.assertNotIn('TODO', lines[16])
    self.assertNotIn(':work:', lines[16])
    self.assertNotIn('code`tick', lines[16])

    self.assertEqual(lines[18].index('teh'), doc.source_lines[18].index('teh'))
    self.assertEqual(
        lines[18].index('link'), doc.source_lines[18].index('link')
    )
    self.assertNotIn('abc-def', lines[18])
    self.assertNotIn('sym', lines[18])
    self.assertNotIn('https://ex.org/bare', lines[18])
    self.assertNotIn('smith2024', lines[19])
    self.assertNotIn('fn:1', lines[19])
    self.assertNotIn('src_py', lines[19])
    self.assertNotIn('short/body-ref', lines[19])
    self.assertEqual(lines[22].index('teh'), doc.source_lines[22].index('teh'))

  def test_prepare_harper_input_org_description_and_caption_inline_parity(self):
    org_text = (
        '#+description: Read [[https://ex.org][=Cache= guide]] with teh.\n'
        '#+caption: Latency for ~worker~ and [fn:1] with teh.\n'
    )
    doc = mask_org.mask_org(org_text, filename='doc.org')
    self.assertEqual(doc.zones[0], models.LineZone.NONE)
    self.assertEqual(doc.zones[1], models.LineZone.NONE)
    self.assertEqual(
        [span.content for span in doc.code_spans], ['Cache', 'worker']
    )

    prepared = harper.prepare_harper_input(doc)
    lines = prepared.split('\n')
    self.assertEqual(len(lines), 2)
    for idx in (0, 1):
      self.assertEqual(len(lines[idx]), len(doc.source_lines[idx]))
      self.assertTrue(lines[idx].startswith('# '))
      self.assertEqual(
          lines[idx].index('teh'), doc.source_lines[idx].index('teh')
      )
    self.assertNotIn('https://ex.org', lines[0])
    self.assertNotIn('Cache', lines[0])
    self.assertIn('guide', lines[0])
    self.assertNotIn('worker', lines[1])
    self.assertNotIn('fn:1', lines[1])

  def test_harper_post_filters_spaces_code_identifiers_and_long_sentences(self):
    md_text = (
        '    - Nested list item with camelCaseId and PascalCaseId.\n'
        'Check HTTPServer and THe and snake_case and foo_barbaz and _typo_.\n'
        'Real  double space here.\n'
        '| Col | Long table cell sentence |\n'
        '| --- | --- |\n'
        '| A | Table cell text |\n'
        'Regular paragraph sentence that is genuinely long.\n'
    )
    doc = lint_prose.mask_markdown(md_text, filename='doc.md')
    unique_cases = (
        # Leading indent Spaces -> suppressed.
        ('Spaces', '    ', 'Leading indent'),
        # camelCase / PascalCase -> suppressed.
        ('SpellCheck', 'camelCaseId', 'Unknown'),
        ('SpellCheck', 'PascalCaseId', 'Unknown'),
        # LongSentences on list item -> suppressed.
        ('LongSentences', '- Nested list item', 'Too long'),
        # Acronym PascalCase -> suppressed; 2-cap Shift-slip THe -> KEPT.
        ('SpellCheck', 'HTTPServer', 'Unknown'),
        ('SpellCheck', 'THe', 'Unknown'),
        # snake_case & adjacent snake subword -> suppressed; _typo_ -> KEPT.
        ('SpellCheck', 'snake_case', 'Unknown'),
        ('SpellCheck', 'barbaz', 'Unknown'),
        ('SpellCheck', 'typo', 'Unknown'),
        # LongSentences inside table -> suppressed.
        ('LongSentences', '| A | Table cell text |', 'Too long'),
        # LongSentences in normal prose -> KEPT.
        ('LongSentences', 'Regular paragraph sentence', 'Too long'),
    )
    lints = [
        test_support.harper_lint(md_text, matched, rule=rule, message=msg)
        for rule, matched, msg in unique_cases
    ]
    # Genuine mid-line double space on line 3 -> KEPT.
    double_space_start = md_text.index('Real  double') + len('Real')
    lints.append({
        'rule': 'Spaces',
        'line': 3,
        'column': len('Real') + 1,
        'matched_text': '  ',
        'message': 'Double space',
        'span': {
            'char_start': double_space_start,
            'char_end': double_space_start + 2,
        },
        'suggestions': [],
    })

    payload = json.dumps([{'file': '0000.md', 'lints': lints}])
    findings = harper.parse_harper_json(payload, {'0000.md': doc})
    self.assertIsNotNone(findings)
    self.assertEqual(
        [(finding.line, finding.rule, finding.match) for finding in findings],
        [
            (2, 'harper.SpellCheck', 'THe'),
            (2, 'harper.SpellCheck', 'typo'),
            (3, 'harper.Spaces', '  '),
            (7, 'harper.LongSentences', 'Regular paragraph sentence'),
        ],
        msg=test_support.format_findings(findings),
    )

  def test_harper_long_sentences_dropped_on_list_continuations(self):
    md_text = (
        '- Bullet starts here\n'
        '  wrapped continuation sentence runs on.\n\n'
        '  Loose indented list paragraph runs on.\n\n'
        'Body paragraph sentence runs on.\n'
    )
    doc = lint_prose.mask_markdown(md_text, filename='doc.md')
    lints = [
        test_support.harper_lint(
            md_text, matched, rule='LongSentences', message='Too long'
        )
        for matched in (
            'wrapped continuation sentence',
            'Loose indented list paragraph',
            'Body paragraph sentence',
        )
    ]
    payload = json.dumps([{'file': '0000.md', 'lints': lints}])
    findings = harper.parse_harper_json(payload, {'0000.md': doc})
    self.assertIsNotNone(findings)
    self.assertEqual(
        [(finding.line, finding.rule, finding.match) for finding in findings],
        [(6, 'harper.LongSentences', 'Body paragraph sentence')],
        msg=test_support.format_findings(findings),
    )

  def test_harper_post_filters_drop_synthetic_org_link_spaces(self):
    # Synthetic Spaces/NoFrenchSpaces from Org link `]]` projection -> dropped.
    org_doc = mask_org.mask_org('See [[id:1][link]] here.\n', filename='a.org')
    prep_lines = harper.prepare_harper_input(org_doc).split('\n')
    idx_close = org_doc.source_lines[0].index(']]')
    synth_payload = json.dumps([{
        'file': '0000.md',
        'lints': [
            {
                'rule': 'Spaces',
                'line': 1,
                'column': idx_close + 1,
                'matched_text': '  ',
                'message': 'Two spaces',
                'span': {'char_start': idx_close, 'char_end': idx_close + 2},
                'suggestions': [],
            },
            {
                'rule': 'NoFrenchSpaces',
                'line': 1,
                'column': idx_close + 1,
                'matched_text': '  ',
                'message': 'French space',
                'span': {'char_start': idx_close, 'char_end': idx_close + 2},
                'suggestions': [],
            },
        ],
    }])
    self.assertEqual(
        harper.parse_harper_json(
            synth_payload,
            {'0000.md': org_doc},
            prepared_lines_by_basename={'0000.md': prep_lines},
        ),
        (),
    )

  def test_harper_batch_flags_merges_dictionaries_and_isolates_same_basenames(
      self,
  ):
    with tempfile.TemporaryDirectory() as tmp_dir:
      home_dir = os.path.join(tmp_dir, 'home')
      harper_cfg_dir = os.path.join(home_dir, '.config', 'harper-ls')
      os.makedirs(harper_cfg_dir)
      with open(
          os.path.join(harper_cfg_dir, 'dictionary.txt'), 'w', encoding='utf-8'
      ) as dict_f:
        dict_f.write('# personal\nUserDictWord\n')

      overlay_dir = os.path.join(tmp_dir, 'overlay')
      vocab_dir = os.path.join(overlay_dir, 'vale_styles', 'vocab')
      os.makedirs(vocab_dir)
      with open(
          os.path.join(vocab_dir, 'accept.txt'), 'w', encoding='utf-8'
      ) as acc_f:
        acc_f.write('OverlayWord\n(?i)RegexSkip\nACME\n')

      dir1 = os.path.join(tmp_dir, 'dir1')
      dir2 = os.path.join(tmp_dir, 'dir2')
      os.makedirs(dir1)
      os.makedirs(dir2)
      file1 = os.path.join(dir1, 'same.md')
      file2 = os.path.join(dir2, 'same.md')
      text1 = 'Line one teh typo.\nLine two a orange.\n'
      text2 = 'Second file teh typo.\n'
      with open(file1, 'w', encoding='utf-8') as f1:
        f1.write(text1)
      with open(file2, 'w', encoding='utf-8') as f2:
        f2.write(text2)

      fake_output = json.dumps([
          {
              'file': '0000.md',
              'lint_count': 2,
              'lints': [
                  test_support.harper_lint(
                      text1,
                      'teh',
                      rule='The',
                      message='Did you mean the?',
                      suggestions=('Replace with: "the"',),
                  ),
                  {
                      'rule': 'AnA',
                      'line': 2,
                      'column': 10,
                      'matched_text': 'a',
                      'message': 'Incorrect article.',
                      'suggestions': ['Replace with: "an"'],
                  },
              ],
          },
          {
              'file': '0001.md',
              'lint_count': 1,
              'lints': [
                  test_support.harper_lint(
                      text2,
                      'teh',
                      rule='The',
                      message='Did you mean the?',
                  ),
              ],
          },
      ])
      fake_harper = test_support.make_exec_stub(tmp_dir, 'harper-cli')
      recorder = _HarperRecorder(
          subprocess.CompletedProcess(
              args=[fake_harper],
              returncode=1,
              stdout=fake_output,
              stderr=(
                  'Note: Using user dictionary at /tmp/d\n'
                  'Error: Lints were found\n'
              ),
          )
      )

      with (
          mock.patch.dict(
              os.environ, test_support.isolated_env(home=home_dir), clear=True
          ),
          recorder.patch(),
      ):
        res = lint_prose.lint_files(
            [file1, file2],
            overlay_dir=overlay_dir,
            glossary=('CustomGlossary',),
            use_vale=False,
            use_harper=True,
            harper_bin=fake_harper,
            use_user_glossary=True,
        )
      self.assertEqual(res.backends, ('structural', 'harper'))
      self.assertEqual(dict(res.skipped_backends), {})
      self.assertTrue(res.ok)
      self.assertEqual(
          [
              (
                  finding.file,
                  finding.line,
                  finding.col,
                  finding.rule,
                  finding.severity,
                  finding.fix,
              )
              for finding in res.findings
          ],
          [
              (file1, 1, 10, 'harper.The', 'warning', 'Replace with: "the"'),
              (file1, 2, 10, 'harper.AnA', 'warning', 'Replace with: "an"'),
              (file2, 1, 13, 'harper.The', 'warning', ''),
          ],
          msg=test_support.format_findings(res.findings),
      )
      self.assertEqual(len(recorder.cmds), 1)
      self.assertEqual(recorder.cmds[0][0], fake_harper)
      first_argv = recorder.cmds[0][1:]
      self.assertIn('--no-parallel', first_argv)
      self.assertIn('--quiet', first_argv)
      self.assertEqual(first_argv[first_argv.index('--format') + 1], 'json')
      self.assertEqual(
          first_argv[first_argv.index('--dialect') + 1], 'American'
      )
      self.assertTrue(recorder.file_dict_is_dirs[0])
      self.assertEqual(recorder.file_dict_entries[0], [])
      self.assertEqual(
          recorder.staged_contents[0],
          {
              '0000.md': 'Line one teh typo.\nLine two a orange.',
              '0001.md': 'Second file teh typo.',
          },
      )
      self.assertIn('UserDictWord', recorder.user_dicts[0])
      self.assertIn('CustomGlossary', recorder.user_dicts[0])
      self.assertIn('OverlayWord', recorder.user_dicts[0])
      self.assertIn('ACME', recorder.user_dicts[0])
      self.assertIn('ACMEs', recorder.user_dicts[0])
      self.assertIn('ASTs', recorder.user_dicts[0])
      self.assertNotIn('(?i)RegexSkip', recorder.user_dicts[0])

  def test_harper_batch_use_user_glossary_false_excludes_host_harper_dict(self):
    # use_user_glossary=False isolates host ~/.config/harper-ls/dictionary.txt.
    with tempfile.TemporaryDirectory() as tmp_dir:
      home_dir = os.path.join(tmp_dir, 'home')
      harper_cfg_dir = os.path.join(home_dir, '.config', 'harper-ls')
      os.makedirs(harper_cfg_dir)
      with open(
          os.path.join(harper_cfg_dir, 'dictionary.txt'), 'w', encoding='utf-8'
      ) as dict_f:
        dict_f.write('UserDictWord\n')

      overlay_dir = os.path.join(tmp_dir, 'overlay')
      vocab_dir = os.path.join(overlay_dir, 'vale_styles', 'vocab')
      os.makedirs(vocab_dir)
      with open(
          os.path.join(vocab_dir, 'accept.txt'), 'w', encoding='utf-8'
      ) as acc_f:
        acc_f.write('OverlayWord\n')

      sample = os.path.join(tmp_dir, 'sample.md')
      with open(sample, 'w', encoding='utf-8') as sample_f:
        sample_f.write('Line one teh typo.\nLine two a orange.\n')

      fake_harper = test_support.make_exec_stub(tmp_dir, 'harper-cli')
      recorder = _HarperRecorder(
          subprocess.CompletedProcess(
              args=[fake_harper],
              returncode=0,
              stdout='[{"file": "0000.md", "lints": []}]',
              stderr='',
          )
      )
      with (
          mock.patch.dict(
              os.environ, test_support.isolated_env(home=home_dir), clear=True
          ),
          recorder.patch(),
      ):
        lint_prose.lint_files(
            [sample],
            overlay_dir=overlay_dir,
            use_vale=False,
            use_harper=True,
            harper_bin=fake_harper,
            use_user_glossary=False,
        )
      self.assertEqual(len(recorder.cmds), 1)
      self.assertNotIn('UserDictWord', recorder.user_dicts[0])
      self.assertIn('OverlayWord', recorder.user_dicts[0])
      self.assertEqual(
          recorder.staged_contents[0],
          {'0000.md': 'Line one teh typo.\nLine two a orange.'},
      )

  def test_harper_batch_maps_subprocess_failures_to_skip_reasons(self):
    doc = lint_prose.mask_markdown('Clean sentence.\n', filename='a.md')
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_bin = test_support.make_exec_stub(tmp_dir, 'harper-cli')
      cases: tuple[tuple[str, _SubprocessOutcome, str, str, bool], ...] = (
          (
              'timeout',
              subprocess.TimeoutExpired(cmd=[fake_bin], timeout=1.0),
              'timeout',
              'timed out',
              False,
          ),
          (
              'bad_dialect',
              subprocess.CompletedProcess(
                  args=[fake_bin],
                  returncode=1,
                  stdout='',
                  stderr=(
                      'Note: Using user dictionary at /tmp/d\n'
                      "Error: Invalid dialect 'bogus'\n"
                  ),
              ),
              'execution_error',
              "Error: Invalid dialect 'bogus'",
              True,
          ),
          (
              'exit1_non_json',
              subprocess.CompletedProcess(
                  args=[fake_bin],
                  returncode=1,
                  stdout='not json error output',
                  stderr='',
              ),
              'execution_error',
              '',
              False,
          ),
          (
              'invalid_json',
              subprocess.CompletedProcess(
                  args=[fake_bin], returncode=0, stdout='{broken', stderr=''
              ),
              'invalid_json',
              '',
              False,
          ),
          (
              'os_error',
              OSError('exec format error'),
              'execution_error',
              'exec format error',
              False,
          ),
      )
      for name, response, want_reason, want_detail, exact in cases:
        with self.subTest(case=name):
          recorder = _HarperRecorder(response)
          with recorder.patch():
            outcome = harper.run_harper_batch(
                ((doc, None),),
                harper_bin=fake_bin,
                use_user_glossary=False,
                timeout_s=1.0,
            )
          self.assertEqual(outcome.skip_reason, want_reason)
          if exact:
            self.assertEqual(outcome.detail, want_detail)
          elif want_detail:
            self.assertIn(want_detail, outcome.detail)

  def test_cli_rejected_harper_bin_override_keeps_json_and_stderr_separate(
      self,
  ):
    with tempfile.TemporaryDirectory() as tmp_dir:
      sample = os.path.join(tmp_dir, 'clean.md')
      with open(sample, 'w', encoding='utf-8') as sample_f:
        sample_f.write('Clean sentence.\n')
      bad_override = os.path.join(tmp_dir, 'missing-harper')
      with mock.patch.dict(
          os.environ, {'LINT_PROSE_HARPER_BIN': bad_override}, clear=False
      ):
        outcome = test_support.run_cli(['--no-vale', '--format=json', sample])
      self.assertEqual(outcome.returncode, 0)
      self.assertEqual(
          outcome.json()['skipped_backends'], {'harper': 'binary_not_found'}
      )
      self.assertIn(
          'skipped harper (binary_not_found; LINT_PROSE_HARPER_BIN='
          f'{bad_override} is not an executable file)',
          outcome.stderr,
      )

  def test_harper_honors_inline_suppressions_disable_and_style_as_info(self):
    doc_text = (
        '<!-- lint-prose: disable-next-line harper.SpellCheck -->\n'
        'zxq suppressed on line 2.\n\n'
        '<!-- vale off -->\n'
        'a orange stays active for harper on line 5.\n'
        '<!-- vale on -->\n\n'
        'teh typo on line 8.\n'
    )
    projected = harper.prepare_harper_input(lint_prose.mask_markdown(doc_text))
    fake_json = json.dumps([{
        'file': '0000.md',
        'lints': [
            test_support.harper_lint(
                projected, 'zxq', rule='SpellCheck', message='Spelling.'
            ),
            {
                'rule': 'AnA',
                'line': 5,
                'column': 1,
                'matched_text': 'a',
                'message': 'Article.',
                'suggestions': [],
            },
            test_support.harper_lint(
                projected, 'teh', rule='The', message='Typo.'
            ),
        ],
    }])
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_harper = test_support.make_exec_stub(tmp_dir, 'harper-cli')
      recorder = _HarperRecorder(
          subprocess.CompletedProcess(
              args=[fake_harper], returncode=1, stdout=fake_json, stderr=''
          )
      )
      with recorder.patch():
        res = lint_prose.lint_text(
            doc_text,
            config=test_support.base_config(),
            use_vale=False,
            use_harper=True,
            harper_bin=fake_harper,
            use_user_glossary=False,
            disabled_rules=('harper.The',),
            strict=True,
        )
        soft = lint_prose.lint_text(
            doc_text,
            config=test_support.base_config(),
            use_vale=False,
            use_harper=True,
            harper_bin=fake_harper,
            use_user_glossary=False,
            disabled_rules=('harper.The',),
            style_as_info=True,
            strict=True,
        )
    self.assertFalse(res.ok)
    self.assertEqual(
        [
            (finding.line, finding.rule, finding.severity)
            for finding in res.findings
        ],
        [(5, 'harper.AnA', 'warning')],
        msg=test_support.format_findings(res.findings),
    )
    self.assertEqual(len(recorder.cmds), 2)
    self.assertEqual(recorder.cmds[0][0], fake_harper)
    first_argv = recorder.cmds[0][1:]
    ignore_val = first_argv[first_argv.index('--ignore') + 1]
    self.assertIn('The', ignore_val.split(','))
    self.assertIn('UseTitleCase', ignore_val.split(','))

    self.assertTrue(soft.ok)
    self.assertEqual(
        [
            (finding.line, finding.rule, finding.severity)
            for finding in soft.findings
        ],
        [(5, 'harper.AnA', 'info')],
    )

  def test_disable_harper_rule_does_not_leak_into_vale_ini(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = test_support.make_exec_stub(tmp_dir, 'vale')
      recorder = _ValeRecorder()
      with recorder.patch():
        lint_prose.lint_text(
            'Clean.\n',
            config=test_support.base_config(),
            use_vale=True,
            vale_bin=fake_vale,
            use_harper=False,
            use_user_glossary=False,
            disabled_rules=('harper.SpellCheck', 'cashpw.Slop'),
        )
      self.assertEqual(len(recorder.ini_texts), 1)
      self.assertIn('cashpw.Slop = NO', recorder.ini_texts[0])
      self.assertNotIn('harper.SpellCheck', recorder.ini_texts[0])

  def test_no_harper_and_safety_only_skip_harper_without_subprocess(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_harper = test_support.make_exec_stub(tmp_dir, 'harper-cli')
      with mock.patch.object(subprocess, 'run', autospec=True) as mock_run:
        no_harper = lint_prose.lint_text(
            'Clean sentence.\n',
            config=test_support.base_config(),
            use_vale=False,
            use_harper=False,
            harper_bin=fake_harper,
            use_user_glossary=False,
        )
        safety = lint_prose.lint_text(
            'I hope this helps.\n',
            config=test_support.base_config(),
            safety_only=True,
            use_vale=False,
            use_harper=True,
            harper_bin=fake_harper,
            use_user_glossary=False,
        )
      mock_run.assert_not_called()
      self.assertEqual(no_harper.backends, ('structural',))
      self.assertEqual(dict(no_harper.skipped_backends), {})
      self.assertEqual(safety.backends, ('structural',))
      self.assertEqual(dict(safety.skipped_backends), {})
      self.assertEqual(
          [finding.rule for finding in safety.findings], ['chatbot-residue']
      )

  def test_prepare_harper_input_masks_email_commit_and_cli_no_harper(
      self,
  ):
    self.assertEqual(
        lint_prose.DEFAULT_HARPER_TIMEOUT_S, models.DEFAULT_HARPER_TIMEOUT_S
    )
    email_doc = mask_inline.mask_email(
        'From: Alice <a@example.com>\n'
        '--text follows this line--\n'
        '> Quoted teh line.\n'
        '<#part type="text/plain">\n'
        'Body teh line.\n'
        '-- \n'
        'Sig teh line.\n',
        filename='*unsent mail*',
    )
    email_lines = harper.prepare_harper_input(email_doc).split('\n')
    self.assertEqual(email_lines, ['', '', '', '', 'Body teh line.', '', ''])

    commit_doc = mask_inline.mask_commit(
        'Fix parser\n\nBody teh line.\n\n'
        'JJ: ignored teh\n'
        '# ignored teh\n'
        '# ------------------------ >8 ------------------------\n'
        '+diff teh line\n',
        filename='COMMIT_EDITMSG',
    )
    commit_lines = harper.prepare_harper_input(commit_doc).split('\n')
    self.assertEqual(commit_lines[:4], ['Fix parser', '', 'Body teh line.', ''])
    self.assertEqual(commit_lines[4:], ['', '', '', ''])

    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_harper = test_support.make_exec_stub(tmp_dir, 'harper-cli')
      sample = os.path.join(tmp_dir, 'sample.md')
      with open(sample, 'w', encoding='utf-8') as sample_f:
        sample_f.write('Clean sentence.\n')
      with (
          mock.patch.dict(
              os.environ, {'LINT_PROSE_HARPER_BIN': fake_harper}, clear=False
          ),
          mock.patch.object(subprocess, 'run', autospec=True) as mock_cli_run,
      ):
        outcome = test_support.run_cli(
            ['--no-vale', '--no-harper', '--format=json', sample]
        )
      mock_cli_run.assert_not_called()
      self.assertEqual(outcome.returncode, 0)
      cli_payload = outcome.json()
      self.assertEqual(cli_payload['backends'], ['structural'])
      self.assertEqual(cli_payload['skipped_backends'], {})

  def test_harper_executes_unmocked_posix_shell_stub(self):
    source = 'Line one teh typo.\n'
    payload = json.dumps([{
        'file': '0000.md',
        'lint_count': 1,
        'lints': [
            test_support.harper_lint(
                source,
                'teh',
                rule='The',
                message="Did you mean 'the'?",
                suggestions=('Replace with: "the"',),
            )
        ],
    }])
    with tempfile.TemporaryDirectory() as tmp_dir:
      stub_harper = test_support.make_exec_stub(
          tmp_dir,
          'harper-cli',
          body=f"#!/bin/sh\nprintf '%s\\n' {shlex.quote(payload)}\nexit 1\n",
      )
      result = lint_prose.lint_text(
          source,
          filename='sample.md',
          config=test_support.base_config(),
          use_vale=False,
          use_harper=True,
          use_user_glossary=False,
          harper_bin=stub_harper,
      )
    self.assertEqual(result.backends, ('structural', 'harper'))
    self.assertEqual(dict(result.skipped_backends), {})
    self.assertEqual(
        [
            (
                finding.line,
                finding.col,
                finding.rule,
                finding.severity,
                finding.backend,
                finding.match,
                finding.fix,
            )
            for finding in result.findings
        ],
        [(
            1,
            10,
            'harper.The',
            'warning',
            'harper',
            'teh',
            'Replace with: "the"',
        )],
        msg=test_support.format_findings(result.findings),
    )
    self.assertEqual(
        [finding.message for finding in result.findings],
        ["Did you mean 'the'?"],
    )


if __name__ == '__main__':
  unittest.main()
