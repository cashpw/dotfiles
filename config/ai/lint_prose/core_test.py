"""Hermetic pure-stdlib unit tests for the `lint_prose` package."""

from collections.abc import Mapping, Sequence
import io
import json
import os
import re
import subprocess
import sys
import tempfile
import textwrap
import unittest
from unittest import mock

from . import config
from . import engine
from . import harper
from . import lint_prose
from . import mask_blocks
from . import mask_inline
from . import mask_org
from . import models
from . import rules_acronyms
from . import rules_cl
from . import rules_patterns
from . import vale


def _rules(result: models.LintResult) -> list[str]:
  return [finding.rule for finding in result.findings]


def _by_rule(result: models.LintResult, rule: str) -> list[models.Finding]:
  return [finding for finding in result.findings if finding.rule == rule]


def _make_exec(path: str) -> str:
  with open(path, 'w', encoding='utf-8') as file_obj:
    file_obj.write('#!/bin/sh\nprintf "{}"\n')
  os.chmod(path, 0o755)
  return path


def _synthetic_overlay_data() -> dict[str, object]:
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


def _load_base_data() -> dict[str, object]:
  profiles_path = os.path.join(config.resolve_base_dir(), 'profiles.json')
  with open(profiles_path, encoding='utf-8') as file_obj:
    return json.load(file_obj)


class MaskerInvariantsAndSyntaxTest(unittest.TestCase):

  def test_mask_markdown_conserves_line_counts_and_char_lengths(self):
    cases = (
        ('empty', ''),
        ('frontmatter_and_bom', '\ufeff---\ntitle: x\n---\n\nBody.\n'),
        (
            'nested_fences_and_comments',
            '````md\n<!-- keep -->\n````\n<!-- note --> hi\n',
        ),
        (
            'inline_details_and_links',
            'Use `<details>` and [a](https://ex.org/x_(1)) <https://a.test>.\n',
        ),
        (
            'tables_and_footnotes',
            'A | B\n--- | ---\n`x` | ---\n\n[^1]: Note.\n',
        ),
        ('crlf_and_ref_def', '[ref]: https://ex.org "See `code`"\r\nBody.\r\n'),
    )
    for name, text in cases:
      with self.subTest(case=name):
        doc = lint_prose.mask_markdown(text)
        self.assertEqual(len(doc.uncommented_lines), len(doc.source_lines))
        self.assertEqual(len(doc.prose_lines), len(doc.source_lines))
        self.assertEqual(len(doc.zones), len(doc.source_lines))
        self.assertEqual(len(doc.suppressions), len(doc.source_lines))
        self.assertEqual(
            [len(line) for line in doc.uncommented_lines],
            [len(line) for line in doc.source_lines],
        )
        self.assertEqual(
            [len(line) for line in doc.prose_lines],
            [len(line) for line in doc.source_lines],
        )

  def test_mask_org_conserves_line_counts_and_char_lengths(self):
    cases = (
        ('empty', ''),
        (
            'blocks_and_drawers',
            (
                ':PROPERTIES:\n:ID: abc\n:END:\n#+title: Doc — Title\n'
                '#+author: Jane\n#+BEGIN_SRC python\nvalue = "—"\n#+END_SRC\n'
                '#+BEGIN_QUOTE\nQuoted — text.\n#+END_QUOTE\n'
                '#+BEGIN: clocktable\n| a | b |\n#+END:\n: fixed output\n'
                '# comment line\n'
                'Prose with =code= and [[https://ex.org][link]].\n'
            ),
        ),
        (
            'tables_noexport_and_citations',
            (
                '* Heading :noexport:\nSkipped text.\n* Visible\n'
                '| A | B |\n|---+---|\n| =x= | --- |\n-----\n'
                'See [cite:@smith2024] and ~10% to ~20%.\n'
            ),
        ),
    )
    for name, org_text in cases:
      with self.subTest(case=name):
        doc = lint_prose.mask_org(org_text, filename='notes.org')
        self.assertEqual(doc.syntax, 'org')
        self.assertEqual(len(doc.uncommented_lines), len(doc.source_lines))
        self.assertEqual(len(doc.prose_lines), len(doc.source_lines))
        self.assertEqual(len(doc.zones), len(doc.source_lines))
        self.assertEqual(len(doc.suppressions), len(doc.source_lines))
        self.assertEqual(
            [len(line) for line in doc.uncommented_lines],
            [len(line) for line in doc.source_lines],
        )
        self.assertEqual(
            [len(line) for line in doc.prose_lines],
            [len(line) for line in doc.source_lines],
        )
    src_doc = lint_prose.mask_org(
        '* Heading\n#+BEGIN_SRC python\nvalue = "—"\n#+END_SRC\nProse.\n',
        filename='notes.org',
    )
    self.assertTrue(bool(src_doc.zones[2] & models.LineZone.FENCE))
    self.assertEqual(src_doc.prose_lines[2].strip(), '')

  def test_five_backtick_fence_wraps_four_backtick_block(self):
    doc = (
        '`````markdown\n'
        '````\n'
        'Em dash — inside nested fence and [^1] and <details>\n'
        '````\n'
        'Still inside five-backtick fence — ignored.\n'
        '`````\n\n'
        'Clean prose outside.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    self.assertTrue(result.ok)
    self.assertEqual(result.findings, ())

  def test_multi_backtick_span_wraps_literal_html_comment(self):
    doc = (
        'Use `` `<!-- keep -->` `` to document comments.\n\n'
        'This em-dash — must still fire because the comment was in code.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    em_findings = _by_rule(result, 'em-dash')
    self.assertEqual(len(em_findings), 1)
    self.assertEqual(em_findings[0].line, 3)

  def test_escaped_bracket_link_and_balanced_parens_url(self):
    doc = (
        'Read [\\[API\\] Service Notes](https://example.org/wiki/Foo_(bar)) '
        'for context.\n'
    )
    masked = lint_prose.mask_markdown(doc)
    self.assertEqual(len(masked.link_dests), 1)
    self.assertEqual(
        masked.link_dests[0].url, 'https://example.org/wiki/Foo_(bar)'
    )
    self.assertTrue(masked.link_dests[0].is_markdown_link)
    self.assertNotIn('example.org', masked.prose_lines[0])

  def test_pipeless_and_colon_continuation_tables_exempted(self):
    doc = (
        '# Report\n\n'
        'Metric | Value | Notes\n'
        '--- | --- | ---\n'
        '`alpha` | --- | `beta` and `gamma` and `delta`\n'
        ': `eps` : --- : `zeta` and `eta` and `theta` :\n\n'
        'Body prose stays plain with enough words to exceed the minimum '
        'word count threshold cleanly without using any inline code spans '
        'at all in this paragraph.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    self.assertEqual(result.findings, ())

  def test_mismatched_table_column_count_not_marked_as_table(self):
    doc = 'Col A | Col B\n--- | --- | ---\n'
    masked = lint_prose.mask_markdown(doc)
    self.assertFalse(bool(masked.zones[0] & models.LineZone.TABLE))
    self.assertFalse(bool(masked.zones[1] & models.LineZone.TABLE))

  def test_inline_backticked_details_does_not_bypass_above_fold_safety(self):
    # `<details>` in inline code must not open LineZone.DETAILS.
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    bug_text = (
        'Use `<details>` to fold verbose logs.\n\n'
        'See https://example.org/internal-spec.md and trivial bug text.\n'
    )
    masked = lint_prose.mask_markdown(bug_text)
    self.assertFalse(bool(masked.zones[0] & models.LineZone.DETAILS))
    self.assertFalse(bool(masked.zones[2] & models.LineZone.DETAILS))

    result = lint_prose.lint_text(
        bug_text,
        profile='bug',
        safety_only=True,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertFalse(result.ok)
    self.assertIn('internal-spec-leak', _rules(result))
    self.assertIn('dismissive-triage', _rules(result))

  def test_escaped_backticks_do_not_open_code_spans(self):
    # Escaped backticks stay literal prose.
    text = r'Use \`HTTP 403\` and \`prod\` in docs, plus \\`real` span.'
    masked = lint_prose.mask_markdown(text)
    self.assertEqual([span.content for span in masked.code_spans], ['real'])
    self.assertIn('HTTP 403', masked.prose_lines[0])
    self.assertNotIn('real', masked.prose_lines[0])

  def test_escaped_backtick_does_not_hide_html_comment_directive(self):
    text = r'Escaped \`<!-- keep -->\` still activates.' + '\nEm — dash.\n'
    masked = lint_prose.mask_markdown(text)
    self.assertIn('*', masked.suppressions[1].disabled_rules)

  def test_reference_link_title_does_not_leak_code_spans(self):
    # Backticks inside a reference-link title are masked.
    text = '[foo]: https://example.com "See `HTTP 403`"\n'
    masked = lint_prose.mask_markdown(text)
    self.assertEqual(masked.code_spans, ())
    self.assertEqual(len(masked.link_dests), 1)
    self.assertEqual(masked.link_dests[0].url, 'https://example.com')

    result = lint_prose.lint_text(text, use_vale=False, use_harper=False)
    self.assertEqual(_by_rule(result, 'backticked-prose'), [])

  def test_link_def_regex_preserves_bracket_prose_and_matches_real_defs(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    prose = (
        '[NOTE]: this race condition is benign and trivial.\n'
        '[NOTE]: benign\n'
        '[NOTE]: http://example.org is broken — fix it.\n'
    )
    masked_prose = lint_prose.mask_markdown(prose)
    self.assertIn('trivial', masked_prose.prose_lines[0])
    self.assertIn('benign', masked_prose.prose_lines[1])
    self.assertIn('\u2014', masked_prose.prose_lines[2])

    result = lint_prose.lint_text(
        prose, profile='bug', use_vale=False, use_harper=False, config=compiled
    )
    self.assertEqual(
        [(finding.rule, finding.line) for finding in result.findings],
        [('dismissive-triage', 1), ('em-dash', 3)],
    )

    real_defs = (
        '[a]: https://example.org/doc "Quoted title"\n'
        "[b]: <https://example.org/a b> 'Single title'\n"
        '[c]: path/to/file.md (Paren title)\n'
        '[d]: #overview\n'
        '[e]: mailto:user@example.org\n'
        '[f]: README.md\n'
    )
    masked_defs = lint_prose.mask_markdown(real_defs)
    self.assertEqual(
        [dest.url for dest in masked_defs.link_dests],
        [
            'https://example.org/doc',
            'https://example.org/a b',
            'path/to/file.md',
            '#overview',
            'mailto:user@example.org',
            'README.md',
        ],
    )
    self.assertTrue(all(not line.strip() for line in masked_defs.prose_lines))


class ConfigParsingTest(unittest.TestCase):

  def test_unknown_pattern_scope_raises_value_error(self):
    # Unknown pattern scopes fail fast during config compilation.
    base = _load_base_data()
    bad_overlay: dict[str, object] = {
        'safety_patterns': [{
            'rule': 'bad-scope',
            'pattern': 'secret',
            'scope': 'above_detail_TYPO',
        }]
    }
    with self.assertRaisesRegex(ValueError, 'Unknown pattern scope'):
      config.parse_config(base, bad_overlay)

  def test_unknown_scope_inside_profile_overrides_raises_value_error(self):
    base = _load_base_data()
    bad_overlay: dict[str, object] = {
        'safety_patterns': [{
            'rule': 'bad-override-scope',
            'pattern': 'secret',
            'profile_overrides': {'bug': {'scope': 'invalid_scope'}},
        }]
    }
    with self.assertRaisesRegex(ValueError, 'Unknown pattern scope'):
      config.parse_config(base, bad_overlay)

  def test_unknown_profile_in_profile_overrides_raises_value_error(self):
    base = _load_base_data()
    bad_overlay: dict[str, object] = {
        'safety_patterns': [{
            'rule': 'bad-profile',
            'pattern': 'secret',
            'profile_overrides': {'unknown-profile': {'scope': 'raw'}},
        }]
    }
    with self.assertRaisesRegex(ValueError, 'Unknown profile'):
      config.parse_config(base, bad_overlay)

  def test_invalid_regex_raises_value_error(self):
    base = _load_base_data()
    bad_overlay: dict[str, object] = {
        'safety_patterns': [{'rule': 'broken-re', 'pattern': '[unclosed'}]
    }
    with self.assertRaisesRegex(ValueError, 'Invalid regex pattern'):
      config.parse_config(base, bad_overlay)

  def test_deep_merge_does_not_mutate_base_nested_lists(self):
    # Nested dicts inside lists must be deep-copied.
    base: dict[str, object] = {'items': [{'count': 1}]}
    merged = config.deep_merge(base, {})
    items = merged['items']
    if not isinstance(items, list):
      self.fail(f'Expected list for items, got {items!r}')
    first = items[0]
    if not isinstance(first, dict):
      self.fail(f'Expected dict for first item, got {first!r}')
    first['count'] = 999
    self.assertEqual(base, {'items': [{'count': 1}]})

  def test_parse_config_deduplicates_set_like_merged_lists(self):
    base = _load_base_data()
    overlay: dict[str, object] = {
        'profiles': {
            'bug': {'vale_disabled_rules': ['cashpw.Slop', 'cashpw.Slop']},
            'cl-desc': {
                'vale_disabled_rules': ['cashpw.Headings', 'cashpw.Slop'],
                'cl_hygiene': {'banned_headers': ['What?', 'Summary']},
            },
        },
        'vale_bin_names': ['alt-vale', 'alt-vale', 'vale-v3'],
        'shortlink_collision_prefixes': ['docs/', 'docs'],
        'shortlink_collision_profiles': ['bug', 'bug'],
        'footer_ignore_prefixes': ['TRAILER:', 'TRAILER:'],
        'required_final_footer_tags': ['TAG=ok', 'TAG=ok'],
    }
    compiled = config.parse_config(base, overlay)
    cl_hygiene = compiled.profiles['cl-desc'].cl_hygiene
    self.assertEqual(
        compiled.profiles['bug'].vale_disabled_rules,
        ('cashpw.Slop',),
    )
    self.assertEqual(
        compiled.profiles['human-doc'].vale_disabled_rules,
        (),
    )
    self.assertEqual(
        compiled.profiles['cl-desc'].vale_disabled_rules,
        ('cashpw.Headings', 'cashpw.Slop'),
    )
    self.assertEqual(compiled.vale_bin_names, ('alt-vale', 'vale-v3'))
    self.assertEqual(cl_hygiene.footer_ignore_prefixes, ('TRAILER:',))
    self.assertEqual(cl_hygiene.required_final_footer_tags, ('TAG=ok',))
    self.assertIn('what?', cl_hygiene.banned_headers)
    self.assertIn('summary', cl_hygiene.banned_headers)
    shortlinks = compiled.shortlink_collisions
    if shortlinks is None:
      self.fail('Expected compiled shortlink_collisions config')
    self.assertEqual(shortlinks.profiles, frozenset({'bug'}))

  def test_vale_bin_names_and_new_structural_config_validation(self):
    base = _load_base_data()
    compiled = config.parse_config(base)
    self.assertEqual(compiled.vale_bin_names, ())
    self.assertTrue(compiled.profiles['human-doc'].nested_list.enabled)
    self.assertEqual(compiled.profiles['human-doc'].nested_list.max_depth, 2)
    self.assertFalse(compiled.profiles['bug'].nested_list.enabled)
    self.assertFalse(compiled.profiles['cl-desc'].nested_list.enabled)
    for profile_name in ('human-doc', 'bug', 'cl-desc'):
      self.assertTrue(compiled.profiles[profile_name].bold_label_echo.enabled)

    clamped = config.parse_config(
        base,
        {'profiles': {'human-doc': {'nested_list': {'max_depth': 0}}}},
    )
    self.assertEqual(clamped.profiles['human-doc'].nested_list.max_depth, 1)

    for bad_value in (
        'alt-vale',
        [''],
        ['bin/vale'],
        [r'bin\vale'],
        ['..'],
        ['../vale'],
        ['.'],
        ['my vale'],
        ['vale\tbin'],
        [123],
    ):
      with self.subTest(bad_value=bad_value):
        with self.assertRaisesRegex(ValueError, 'vale_bin_names'):
          config.parse_config(base, {'vale_bin_names': bad_value})

    with self.assertRaisesRegex(ValueError, 'enabled'):
      config.parse_config(
          base,
          {'profiles': {'human-doc': {'bold_label_echo': {'enabled': 'yes'}}}},
      )
    with self.assertRaisesRegex(ValueError, 'enabled'):
      config.parse_config(
          base,
          {'profiles': {'human-doc': {'nested_list': {'enabled': 'true'}}}},
      )

  def test_profile_overrides_shares_regex_and_applies_per_profile_scopes(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    spec_rules = [
        rule
        for rule in compiled.safety_patterns
        if rule.rule == 'internal-spec-leak'
    ]
    self.assertEqual(len(spec_rules), 3)
    self.assertIs(spec_rules[0].regex, spec_rules[1].regex)
    self.assertIs(spec_rules[1].regex, spec_rules[2].regex)

    by_profile = {next(iter(rule.profiles or ())): rule for rule in spec_rules}
    self.assertEqual(by_profile['bug'].scope, models.PatternScope.ABOVE_DETAILS)
    self.assertEqual(
        by_profile['human-doc'].scope, models.PatternScope.NON_FOR_AGENTS
    )
    self.assertEqual(
        by_profile['cl-desc'].scope, models.PatternScope.RAW_AND_URLS
    )

  def test_load_config_caches_by_mtime_and_invalidates_on_change(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      os.makedirs(overlay_dir)
      overlay_path = os.path.join(overlay_dir, 'overlay.json')
      with open(overlay_path, 'w', encoding='utf-8') as file_obj:
        json.dump({'required_final_footer_tags': ['TAG=v1']}, file_obj)

      first = lint_prose.load_config(overlay_dir=overlay_dir)
      second = lint_prose.load_config(overlay_dir=overlay_dir)
      self.assertIs(first, second)
      self.assertEqual(
          first.profiles['cl-desc'].cl_hygiene.required_final_footer_tags,
          ('TAG=v1',),
      )

      with open(overlay_path, 'w', encoding='utf-8') as file_obj:
        json.dump(
            {'required_final_footer_tags': ['TAG=v2', 'EXTRA=1']}, file_obj
        )
      third = lint_prose.load_config(overlay_dir=overlay_dir)
      self.assertIsNot(first, third)
      self.assertEqual(
          third.profiles['cl-desc'].cl_hygiene.required_final_footer_tags,
          ('TAG=v2', 'EXTRA=1'),
      )

  def test_explicit_overlay_dir_overrides_env_var(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      env_overlay = os.path.join(tmp_dir, 'env_overlay')
      empty_overlay = os.path.join(tmp_dir, 'empty_overlay')
      os.makedirs(env_overlay)
      os.makedirs(empty_overlay)
      with open(
          os.path.join(env_overlay, 'overlay.json'), 'w', encoding='utf-8'
      ) as file_obj:
        json.dump({'required_final_footer_tags': ['TAG=env']}, file_obj)

      with mock.patch.dict(os.environ, {'LINT_PROSE_OVERLAY_DIR': env_overlay}):
        from_env = lint_prose.load_config()
        self.assertEqual(
            from_env.profiles['cl-desc'].cl_hygiene.required_final_footer_tags,
            ('TAG=env',),
        )
        from_explicit = lint_prose.load_config(overlay_dir=empty_overlay)
        self.assertEqual(
            from_explicit.profiles[
                'cl-desc'
            ].cl_hygiene.required_final_footer_tags,
            (),
        )

  def test_missing_overlay_env_var_raises_file_not_found(self):
    with mock.patch.dict(
        os.environ, {'LINT_PROSE_OVERLAY_DIR': '/nonexistent/overlay/dir'}
    ):
      with self.assertRaisesRegex(FileNotFoundError, 'LINT_PROSE_OVERLAY_DIR'):
        config.resolve_overlay_dir()

  def test_optional_profiles_empty_disables_and_non_sequence_raises(self):
    base = _load_base_data()
    disabled_overlay: dict[str, object] = {
        'safety_patterns': [{
            'rule': 'disabled-rule',
            'pattern': 'canary',
            'profiles': [],
        }]
    }
    compiled = config.parse_config(base, disabled_overlay)
    disabled_rule = next(
        rule
        for rule in compiled.safety_patterns
        if rule.rule == 'disabled-rule'
    )
    self.assertEqual(disabled_rule.profiles, frozenset())
    res = lint_prose.lint_text(
        'canary text.\n',
        profile='human-doc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(_by_rule(res, 'disabled-rule'), [])

    bad_overlay: dict[str, object] = {
        'safety_patterns': [{
            'rule': 'bad-profiles',
            'pattern': 'canary',
            'profiles': 'bug',
        }]
    }
    with self.assertRaisesRegex(ValueError, 'Invalid profiles'):
      config.parse_config(base, bad_overlay)

  def test_unknown_severity_raises_value_error(self):
    base = _load_base_data()
    for bad_severity in ('eror', 'critical', 42):
      with self.subTest(severity=bad_severity):
        bad_overlay: dict[str, object] = {
            'safety_patterns': [{
                'rule': 'bad-sev',
                'pattern': 'canary',
                'severity': bad_severity,
            }]
        }
        with self.assertRaisesRegex(ValueError, 'severity'):
          config.parse_config(base, bad_overlay)

  def test_malformed_pattern_entries_raise_value_error(self):
    base = _load_base_data()
    bad_entries: tuple[object, ...] = (
        '',
        123,
        {'regex': 'foo'},
        {'pattern': ''},
    )
    for bad_entry in bad_entries:
      with self.subTest(entry=bad_entry):
        with self.assertRaisesRegex(ValueError, 'pattern|Pattern'):
          config.parse_config(base, {'safety_patterns': [bad_entry]})
        with self.assertRaisesRegex(ValueError, 'pattern|Pattern'):
          config.parse_config(base, {'backticked_prose_patterns': [bad_entry]})

  def test_require_markdown_tag_null_disables_and_non_string_raises(self):
    base = _load_base_data()
    compiled_null = config.parse_config(
        base,
        {
            'profiles': {
                'cl-desc': {'cl_hygiene': {'require_markdown_tag': None}}
            }
        },
    )
    self.assertEqual(
        compiled_null.profiles['cl-desc'].cl_hygiene.require_markdown_tag, ''
    )
    res = lint_prose.lint_text(
        'Fix parser\n\nSee `symbol` in body.\n',
        profile='cl-desc',
        use_vale=False,
        use_harper=False,
        config=compiled_null,
    )
    self.assertEqual(_by_rule(res, 'cl-hygiene'), [])

    with self.assertRaisesRegex(ValueError, 'require_markdown_tag'):
      config.parse_config(
          base,
          {
              'profiles': {
                  'cl-desc': {'cl_hygiene': {'require_markdown_tag': 7}}
              }
          },
      )

  def test_non_boolean_config_values_raise_value_error(self):
    base = _load_base_data()
    with self.assertRaisesRegex(ValueError, 'Invalid boolean'):
      config.parse_config(
          base,
          {
              'profiles': {
                  'human-doc': {'backtick_density': {'enabled': 'false'}}
              }
          },
      )
    with self.assertRaisesRegex(ValueError, 'Invalid boolean'):
      config.parse_config(
          base,
          {
              'safety_patterns': [{
                  'rule': 'bad-bool',
                  'pattern': 'canary',
                  'ignorecase': 'false',
              }]
          },
      )

  def test_footnote_mode_enum_parsing_and_conflict_rejection(self):
    base = _load_base_data()
    compiled = config.parse_config(base)
    self.assertEqual(
        compiled.profiles['human-doc'].footnote_integrity.mode,
        models.FootnoteMode.VALIDATE,
    )
    self.assertEqual(
        compiled.profiles['bug'].footnote_integrity.mode,
        models.FootnoteMode.BAN_ALL,
    )
    self.assertEqual(
        compiled.profiles['cl-desc'].footnote_integrity.mode,
        models.FootnoteMode.BAN_ALL,
    )

    override = config.parse_config(
        base,
        {'profiles': {'bug': {'footnote_integrity': {'mode': 'disabled'}}}},
    )
    self.assertEqual(
        override.profiles['bug'].footnote_integrity.mode,
        models.FootnoteMode.DISABLED,
    )

    with self.assertRaisesRegex(ValueError, 'conflicts with ban_all=True'):
      config.parse_config(
          base,
          {
              'profiles': {
                  'human-doc': {
                      'footnote_integrity': {'enabled': False, 'ban_all': True}
                  }
              }
          },
      )
    with self.assertRaisesRegex(ValueError, 'Unknown footnote_integrity mode'):
      config.parse_config(
          base,
          {
              'profiles': {
                  'human-doc': {'footnote_integrity': {'mode': 'bogus'}}
              }
          },
      )

  def test_invalid_json_overlay_raises_value_error(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      with open(
          os.path.join(tmp_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as file_obj:
        file_obj.write('{not valid json')
      with self.assertRaisesRegex(ValueError, 'Invalid JSON'):
        lint_prose.load_config(overlay_dir=tmp_dir)

  def test_unknown_profile_in_lint_text_raises_value_error(self):
    with self.assertRaisesRegex(ValueError, 'Unknown profile'):
      lint_prose.lint_text(
          'Clean.\n', profile='nonexistent', use_vale=False, use_harper=False
      )


class BacktickRulesTest(unittest.TestCase):

  def test_density_warning_threshold(self):
    words = ' '.join(['word'] * 120)
    result = lint_prose.lint_text(
        f'{words} `one` and `two`.\n', use_vale=False, use_harper=False
    )
    density = _by_rule(result, 'backtick-density')
    self.assertEqual(len(density), 1)
    self.assertEqual(density[0].severity, 'warning')
    self.assertTrue(result.ok)

  def test_density_error_threshold(self):
    words = ' '.join(['word'] * 120)
    result = lint_prose.lint_text(
        f'{words} `one`, `two`, and `three`.\n',
        use_vale=False,
        use_harper=False,
    )
    errors = [
        finding
        for finding in _by_rule(result, 'backtick-density')
        if finding.severity == 'error'
    ]
    self.assertEqual(len(errors), 1)
    self.assertFalse(result.ok)

  def test_short_snippet_flags_crowded_sentence(self):
    result = lint_prose.lint_text(
        'Use `alpha`, `beta`, and `gamma` right here.\n',
        use_vale=False,
        use_harper=False,
    )
    density = _by_rule(result, 'backtick-density')
    self.assertEqual(len(density), 1)
    self.assertEqual(density[0].severity, 'warning')

  def test_exempt_zones_skip_backtick_density(self):
    doc = (
        '# Guide\n\n'
        'This intro has plain words and zero code spans so the body stays '
        'clean across more than twenty ordinary English words in prose.\n\n'
        'See note[^1] for details.\n\n'
        '[^1]: Footnote with `a`, `b`, `c`, `d` on line one.\n'
        '    Continuation with `e`, `f`, `g`, `h` also masked.\n\n'
        '## For agents\n\n'
        'Use `sym_a`, `sym_b`, `sym_c`, `sym_d`.\n\n'
        '## Implementation Reference\n\n'
        'Symbols: `x1`, `x2`, `x3`, `x4`, `x5`.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    self.assertEqual(_by_rule(result, 'backtick-density'), [])

  def test_sibling_heading_after_appendix_resumes_backtick_density(self):
    doc = (
        '# Guide\n\n'
        '## Appendix\n\n'
        'Symbols `a`, `b`, `c`, `d` stay exempt.\n\n'
        '### Sub-appendix\n\n'
        'Nested `e`, `f`, `g`, `h` stay exempt.\n\n'
        '## Next section\n\n'
        'Use `alpha`, `beta`, and `gamma` right here.\n'
    )
    masked = lint_prose.mask_markdown(doc)
    self.assertTrue(bool(masked.zones[4] & models.LineZone.APPENDIX))
    self.assertTrue(bool(masked.zones[8] & models.LineZone.APPENDIX))
    self.assertFalse(bool(masked.zones[10] & models.LineZone.APPENDIX))
    self.assertFalse(bool(masked.zones[12] & models.LineZone.APPENDIX))

    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    density = _by_rule(result, 'backtick-density')
    self.assertEqual(
        [(finding.line, finding.match) for finding in density],
        [
            (13, 'alpha'),
        ],
    )

  def test_backticked_prose_flags_plain_tokens(self):
    bad = 'Returned `HTTP 403` at `P95` affecting `12.5%` of traffic.\n'
    result = lint_prose.lint_text(bad, use_vale=False, use_harper=False)
    matches = [
        finding.match for finding in _by_rule(result, 'backticked-prose')
    ]
    self.assertEqual(matches, ['HTTP 403', 'P95', '12.5%'])

  def test_backticked_prose_allows_flags_and_code_identifiers(self):
    clean = (
        'Flags `--status=403` and `HTTP_403` and `0` and `` `HTTP 403` `` '
        'stay clean.\n'
    )
    result = lint_prose.lint_text(clean, use_vale=False, use_harper=False)
    self.assertEqual(_by_rule(result, 'backticked-prose'), [])


class EmDashAndTypographyTest(unittest.TestCase):

  def test_em_dash_variants_and_exclusions(self):
    doc = (
        '---\n'
        'title: Frontmatter\n'
        '---\n\n'
        'Section Title\n'
        '---\n\n'
        'Spaced ASCII --- works cleanly.\n'
        'Arrows ----> and four ---- hyphens stay clean.\n\n'
        '---\n\n'
        '| Col | Val |\n'
        '| --- | --- |\n'
        '| A   | --- |\n\n'
        'Inline `a---b` and `—` stay clean.\n'
        'Unicode — fails here.\n'
        'Unspaced foo---bar fails too.\n'
        'Half-spaced foo--- bar and foo ---bar fail.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    em_findings = _by_rule(result, 'em-dash')
    self.assertEqual(
        [(finding.line, finding.match) for finding in em_findings],
        [
            (18, '\u2014'),
            (19, '---'),
            (20, '---'),
            (20, '---'),
        ],
    )

  def test_typography_invisible_unicode_and_zwj_exemptions(self):
    doc = (
        '\ufeff---\n'
        'title: Test\n'
        '---\n\n'
        'Family \U0001F468\u200d\U0001F469\u200d\U0001F467 and '
        'flag \U0001F3F3\ufe0f\u200d\U0001F308 stay clean.\n'
        'Stray zwj a\u200db, zwsp\u200b, and nbsp\u00a0fail.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    matches = [finding.match for finding in _by_rule(result, 'typography')]
    self.assertEqual(matches, ['U+FEFF', 'U+200D', 'U+200B', 'U+00A0'])

  def test_typography_curly_quotes_latex_and_leading_emojis(self):
    doc = (
        '## \U0001F680 Rocket Heading\n\n'
        '- \u2705 Check item\n\n'
        '| Status | Note |\n'
        '| --- | --- |\n'
        '| \u2705 | Table emoji allowed |\n\n'
        'Curly \u201cquotes\u201d, $$x + y$$, and \\frac{1}{2} fail.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    typo = _by_rule(result, 'typography')
    warnings = [
        finding.match for finding in typo if finding.severity == 'warning'
    ]
    errors = [finding.match for finding in typo if finding.severity == 'error']
    self.assertEqual(warnings, ['\U0001F680', '\u2705'])
    self.assertEqual(errors, ['\u201c', '\u201d', '$$x + y$$', '\\frac'])

  def test_multiline_display_math_block_vs_lone_shell_pid(self):
    doc = 'Current shell PID $$ is logged.\n\n$$\na + b = c\n$$\n'
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    math_errs = _by_rule(result, 'typography')
    self.assertEqual(
        [(finding.line, finding.match) for finding in math_errs], [(3, '$$')]
    )


class BoldColonWallAndFootnotesTest(unittest.TestCase):

  def test_bold_colon_wall_exemptions(self):
    clean = (
        '# Design Title\n\n'
        '- **Author:** Jane\n'
        '- **Status:** Draft\n'
        '- **Date:** 2026-01-01\n'
        '- **Area:** Storage\n\n'
        '## Options\n\n'
        '1. **Option one:** Keep existing layout.\n'
        '2. **Option two:** Migrate incrementally.\n'
        '3. **Option three:** Rebuild from scratch.\n'
        '4. **Option four:** Defer until next quarter.\n\n'
        '**Lead sentence.** Normal body prose follows here.\n'
    )
    result = lint_prose.lint_text(clean, use_vale=False, use_harper=False)
    self.assertEqual(_by_rule(result, 'bold-colon-wall'), [])

  def test_bold_colon_wall_consecutive_error(self):
    wall = (
        '## Findings\n\n'
        '- **One:** First item.\n'
        '- **Two**: Second item.\n'
        '- **Three:** Third item.\n'
        '- **Four:** Fourth item.\n'
    )
    result = lint_prose.lint_text(wall, use_vale=False, use_harper=False)
    findings = _by_rule(result, 'bold-colon-wall')
    self.assertEqual([finding.severity for finding in findings], ['error'])

  def test_bold_colon_wall_ratio_and_whole_paragraph_warnings(self):
    doc = (
        '## Findings\n\n'
        '- **One:** First.\n'
        '- **Two:** Second.\n'
        '- Plain third item.\n'
        '- **Four:** Fourth.\n\n'
        '**This entire paragraph is wrapped in bold formatting.**\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    findings = _by_rule(result, 'bold-colon-wall')
    self.assertEqual(
        [(finding.line, finding.severity) for finding in findings],
        [(3, 'warning'), (8, 'warning')],
    )
    self.assertIn(
        'unordered list items use bold-colon leads', findings[0].message
    )
    self.assertIn('Entire paragraph is wrapped in bold', findings[1].message)

  def test_bold_label_echo_markdown_and_org_matches(self):
    md_doc = textwrap.dedent("""\
        ## Behavior

        - **Cache:** Cache stores recent keys.
        * **Cache**: The cache evicts old entries.
        + [ ] **The cache:** Cache stays bounded.
        1. **Memory safety:** Memory safety prevents crashes.
        2) [x] **Memory safety**: The memory safety model holds.
        - **Timeout:** Timeouts abort stalled calls.
        - **Retry:** Retries use exponential backoff.
        - **Retries:** Retry budgets cap traffic.
        - **Batch:** Batches flush every second.
        - **Latency:** Latencies stay under 10 ms.
        - **Error:** An error aborts the write.
        - **Docs:** [Docs](https://example.com/setup) explain installs.
        - **Docs setup:** [Docs](https://example.com/setup) setup covers installs.
    """)
    with tempfile.TemporaryDirectory() as empty_dir:
      result = lint_prose.lint_text(
          md_doc, overlay_dir=empty_dir, use_vale=False, use_harper=False
      )
    echoes = _by_rule(result, 'bold-label-echo')
    self.assertEqual(
        [
            (
                finding.line,
                finding.severity,
                finding.non_overridable,
                finding.match,
            )
            for finding in echoes
        ],
        [
            (3, 'error', False, 'Cache'),
            (4, 'error', False, 'Cache'),
            (5, 'error', False, 'The cache'),
            (6, 'error', False, 'Memory safety'),
            (7, 'error', False, 'Memory safety'),
            (8, 'error', False, 'Timeout'),
            (9, 'error', False, 'Retry'),
            (10, 'error', False, 'Retries'),
            (11, 'error', False, 'Batch'),
            (12, 'error', False, 'Latency'),
            (13, 'error', False, 'Error'),
            (14, 'error', False, 'Docs'),
            (15, 'error', False, 'Docs setup'),
        ],
    )

    org_doc = textwrap.dedent("""\
        * Behavior

        - *Cache:* Cache stores recent keys.
        + *Cache*: The cache evicts old entries.
          * **Retries:** Retries back off after failures.
        1. [X] *Memory safety:* Memory safety prevents crashes.
        2) [-] **Latency**: Latencies stay bounded.
        - *Docs:* [[https://example.com/setup][Docs]] explain installs.
        - *Docs setup:* [[https://example.com/setup][Docs]] setup covers installs.
    """)
    with tempfile.TemporaryDirectory() as empty_dir:
      org_res = lint_prose.lint_text(
          org_doc,
          filename='notes.org',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
      )
    org_echoes = _by_rule(org_res, 'bold-label-echo')
    self.assertEqual(
        [
            (finding.line, finding.severity, finding.match)
            for finding in org_echoes
        ],
        [
            (3, 'error', 'Cache'),
            (4, 'error', 'Cache'),
            (5, 'error', 'Retries'),
            (6, 'error', 'Memory safety'),
            (7, 'error', 'Latency'),
            (8, 'error', 'Docs'),
            (9, 'error', 'Docs setup'),
        ],
    )

    for profile in ('bug', 'cl-desc'):
      with self.subTest(profile=profile):
        sample = 'Update cache\n\n- **Cache:** Cache stores keys.\n'
        with tempfile.TemporaryDirectory() as empty_dir:
          prof_res = lint_prose.lint_text(
              sample,
              profile=profile,
              require_footers=False,
              overlay_dir=empty_dir,
              use_vale=False,
              use_harper=False,
          )
        self.assertEqual(
            [
                finding.match
                for finding in _by_rule(prof_res, 'bold-label-echo')
            ],
            ['Cache'],
        )

    wall_and_echo = textwrap.dedent("""\
        ## Behavior

        - **One:** First item.
        - **Two:** Second item.
        - **Three:** Third item.
        - **Cache:** Cache stores keys.
    """)
    echo_off_cfg = config.parse_config(
        _load_base_data(),
        {'profiles': {'human-doc': {'bold_label_echo': {'enabled': False}}}},
    )
    echo_off_res = lint_prose.lint_text(
        wall_and_echo, config=echo_off_cfg, use_vale=False, use_harper=False
    )
    self.assertEqual(_by_rule(echo_off_res, 'bold-label-echo'), [])
    self.assertEqual(len(_by_rule(echo_off_res, 'bold-colon-wall')), 1)

    wall_off_cfg = config.parse_config(
        _load_base_data(),
        {
            'profiles': {
                'human-doc': {
                    'bold_colon_wall': {'enabled': False},
                    'bold_label_echo': {'enabled': True},
                }
            }
        },
    )
    wall_off_res = lint_prose.lint_text(
        wall_and_echo, config=wall_off_cfg, use_vale=False, use_harper=False
    )
    self.assertEqual(_by_rule(wall_off_res, 'bold-colon-wall'), [])
    self.assertEqual(
        [
            finding.match
            for finding in _by_rule(wall_off_res, 'bold-label-echo')
        ],
        ['Cache'],
    )

  def test_bold_label_echo_negative_cases_and_exemptions(self):
    md_clean = textwrap.dedent("""\
        # Design Title

        - **Status:** Status is draft in top metadata.

        ## Negative cases

        - **Error handling:** Error messages include the request ID.
        - **`Cache`:** Cache stores recent entries.
        - **Cache:** `Cache` stores recent entries.
        - **Cache:** `foo` Cache stores recent entries.
        - **Cache:** The `cache` stores recent entries.
        - **Memory safety:** Memory `safety` prevents crashes.
        - **Docs:** https://example.com/setup docs cover installs.
        - **Docs:** <https://example.com/setup> docs cover installs.
        - **Docs:** The https://example.com/setup docs cover installs.
        - **Docs setup:** Docs https://example.com/setup setup covers installs.
        - **IO:** IOs complete quickly.
        - **A:** A new approach avoids lock contention.
        - **---:** ---
        - **Cache:**

        ```markdown
        - **Cache:** Cache inside fence stays quiet.
        ```

        | Column | Value |
        | :--- | :--- |
        | Item | - **Cache:** Cache inside table stays quiet. |

        Note[^1].

        [^1]:
            - **Cache:** Cache inside footnote stays quiet.
    """)
    with tempfile.TemporaryDirectory() as empty_dir:
      md_res = lint_prose.lint_text(
          md_clean, overlay_dir=empty_dir, use_vale=False, use_harper=False
      )
    self.assertEqual(_by_rule(md_res, 'bold-label-echo'), [])

    org_clean = textwrap.dedent("""\
        #+title: Org exemptions

        - *Status:* Status in top metadata stays quiet.

        * *Cache:* Cache in heading is not a bullet

        - *Error handling:* Error messages include the request ID.
        - *=Cache=:* Cache stores recent entries.
        - *Use =Cache=:* Use cache entries.
        - *Cache:* =Cache= stores recent entries.
        - *Cache:* ~foo~ Cache stores recent entries.
        - *Docs:* https://example.com/setup docs cover installs.
        - *Docs:* <https://example.com/setup> docs cover installs.
        - *Docs:* [[https://example.com/setup]] docs cover installs.
        - *Docs:* [[file:setup.org]] docs cover installs.
        - *Docs:* [cite:@knuth] docs cover installs.
        - *Docs:* [cite/t:@knuth] docs cover installs.

        * Scratch :noexport:

        - *Cache:* Cache inside noexport stays quiet.
    """)
    with tempfile.TemporaryDirectory() as empty_dir:
      org_res = lint_prose.lint_text(
          org_clean,
          filename='notes.org',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
      )
    self.assertEqual(_by_rule(org_res, 'bold-label-echo'), [])

  def test_bold_label_echo_suppression_and_style_as_info(self):
    md_suppressed = (
        '<!-- lint-prose: disable-next-line bold-label-echo -->\n'
        '- **Cache:** Cache stores keys.\n'
    )
    org_suppressed = (
        '# lint-prose: disable-next-line bold-label-echo\n'
        '- *Cache:* Cache stores keys.\n'
    )
    with tempfile.TemporaryDirectory() as empty_dir:
      self.assertEqual(
          _by_rule(
              lint_prose.lint_text(
                  md_suppressed,
                  overlay_dir=empty_dir,
                  use_vale=False,
                  use_harper=False,
              ),
              'bold-label-echo',
          ),
          [],
      )
      self.assertEqual(
          _by_rule(
              lint_prose.lint_text(
                  org_suppressed,
                  filename='notes.org',
                  overlay_dir=empty_dir,
                  use_vale=False,
                  use_harper=False,
              ),
              'bold-label-echo',
          ),
          [],
      )
      cli_disabled = lint_prose.lint_text(
          '- **Cache:** Cache stores keys.\n',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
          disabled_rules=('bold-label-echo',),
      )
      self.assertEqual(_by_rule(cli_disabled, 'bold-label-echo'), [])

      soft = lint_prose.lint_text(
          '- **Cache:** Cache stores keys.\n',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
          style_as_info=True,
          strict=True,
      )
    self.assertTrue(soft.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft.findings],
        [('bold-label-echo', 'info')],
    )

  def test_nested_bullet_depth_markdown_and_org(self):
    md_doc = textwrap.dedent("""\
        # Design

        - Top metadata
          - Level 2 metadata
            - Level 3 metadata is skipped

        ## Body

        - Level 1
          - Level 2a
            continuation line stays inside list
            - Level 3a flags once
            - Level 3b does not duplicate
              - Level 4 does not duplicate
          - Level 2b resets depth
            - Level 3c flags again

        Paragraph resets active list.

        - Loose level 1

          Indented continuation paragraph stays in list.

          1. Loose level 2

             - Loose level 3 flags once

        ## Appendix

        - Level 1 in appendix
          - Level 2 in appendix
            - Level 3 in appendix is skipped

        ## For agents

        - Level 1 in for-agents
          - Level 2 in for-agents
            - Level 3 in for-agents is skipped

        <details>

        <summary>Details</summary>

        - Level 1 in details
          - Level 2 in details
            - Level 3 in details is skipped

        </details>
    """)
    with tempfile.TemporaryDirectory() as empty_dir:
      md_res = lint_prose.lint_text(
          md_doc,
          profile='human-doc',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
      )
    nested_md = _by_rule(md_res, 'nested-bullet-depth')
    self.assertEqual(
        [
            (finding.line, finding.severity, finding.col)
            for finding in nested_md
        ],
        [(12, 'warning', 5), (16, 'warning', 5), (26, 'warning', 6)],
    )
    self.assertIn('3 levels deep (max 2)', nested_md[0].message)

    org_doc = (
        '* Body\n\n'
        '- Level 1\n'
        '  + Level 2\n'
        '    * Level 3 flags once\n'
        '    * Level 3 sibling suppressed\n'
        '  1) Level 2 resets\n'
        '\t- Tab level 3 flags again\n'
        '* Next heading resets\n'
        '    - Indented new list starts at depth 1\n'
        '* Scratch :noexport:\n'
        '- L1\n'
        '  - L2\n'
        '    - L3 skipped in noexport\n'
    )
    with tempfile.TemporaryDirectory() as empty_dir:
      org_res = lint_prose.lint_text(
          org_doc,
          filename='doc.org',
          profile='human-doc',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
      )
    nested_org = _by_rule(org_res, 'nested-bullet-depth')
    self.assertEqual(
        [(finding.line, finding.severity) for finding in nested_org],
        [(5, 'warning'), (8, 'warning')],
    )

  def test_nested_bullet_depth_indented_blocks_keep_list_and_top_level_resets(
      self,
  ):
    md_embedded = textwrap.dedent("""\
        ## Embedded blocks

        - Level 1
          - Level 2 with indented fence

            ```bash
        echo "col zero interior"
            ```

            - Level 3 after fence flags once
              ```bash
              echo "inside level 3"
              ```
            - Level 3 sibling after fence does not duplicate

          - Level 2 with indented table

            | Key | Value |
            | :--- | :--- |
            | a | b |

            - Level 3 after table flags

        - Reset by top-level fence
          - Level 2

        ```bash
          indented interior line
        ```

            - New list after top-level fence starts at depth 1

        - Reset by top-level table
          - Level 2

        | Key | Value |
        | :--- | :--- |
        | a | b |

            - New list after top-level table starts at depth 1

        - Reset by adjacent top-level fence
          - Level 2
        ```bash
          indented interior line
        ```
            - New list after adjacent top-level fence starts at depth 1
    """)
    with tempfile.TemporaryDirectory() as empty_dir:
      md_res = lint_prose.lint_text(
          md_embedded,
          profile='human-doc',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
      )
    self.assertEqual(
        [
            (finding.line, finding.severity)
            for finding in _by_rule(md_res, 'nested-bullet-depth')
        ],
        [(10, 'warning'), (22, 'warning')],
    )

    org_embedded = textwrap.dedent("""\
        * Embedded blocks

        - Level 1
          - Level 2 with indented quote

            #+begin_quote
        Quoted line at column zero.
            #+end_quote

            - Level 3 after quote flags

          - Level 2 with indented table
            | Key | Value |
            |-----+-------|
            | a   | b     |
            - Level 3 after table flags

          - Level 2 with indented src block
            #+begin_src bash
        echo "col zero src"
            #+end_src
            - Level 3 after src flags

        - Reset by top-level quote
          - Level 2

        #+begin_quote
          Indented interior quote line.
        #+end_quote

            - New list after top-level quote starts at depth 1
    """)
    with tempfile.TemporaryDirectory() as empty_dir:
      org_res = lint_prose.lint_text(
          org_embedded,
          filename='doc.org',
          profile='human-doc',
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
      )
    self.assertEqual(
        [
            (finding.line, finding.severity)
            for finding in _by_rule(org_res, 'nested-bullet-depth')
        ],
        [(10, 'warning'), (16, 'warning'), (22, 'warning')],
    )

  def test_nested_bullet_depth_profiles_suppression_and_style_as_info(self):
    deep_md = '- L1\n  - L2\n    - L3\n'
    with tempfile.TemporaryDirectory() as empty_dir:
      for profile in ('bug', 'cl-desc'):
        with self.subTest(profile=profile):
          res = lint_prose.lint_text(
              'Subject line\n\n' + deep_md,
              profile=profile,
              require_footers=False,
              overlay_dir=empty_dir,
              use_vale=False,
              use_harper=False,
          )
          self.assertEqual(_by_rule(res, 'nested-bullet-depth'), [])

      suppressed_md = (
          '- L1\n'
          '  - L2\n'
          '    <!-- lint-prose: disable-next-line nested-bullet-depth -->\n'
          '    - L3\n'
      )
      self.assertEqual(
          _by_rule(
              lint_prose.lint_text(
                  suppressed_md,
                  overlay_dir=empty_dir,
                  use_vale=False,
                  use_harper=False,
              ),
              'nested-bullet-depth',
          ),
          [],
      )
      suppressed_org = (
          '- L1\n'
          '  - L2\n'
          '    # lint-prose: disable-next-line nested-bullet-depth\n'
          '    - L3\n'
      )
      self.assertEqual(
          _by_rule(
              lint_prose.lint_text(
                  suppressed_org,
                  filename='doc.org',
                  overlay_dir=empty_dir,
                  use_vale=False,
                  use_harper=False,
              ),
              'nested-bullet-depth',
          ),
          [],
      )
      soft = lint_prose.lint_text(
          deep_md,
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
          style_as_info=True,
          strict=True,
      )
    self.assertTrue(soft.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft.findings],
        [('nested-bullet-depth', 'info')],
    )

    depth3_cfg = config.parse_config(
        _load_base_data(),
        {'profiles': {'human-doc': {'nested_list': {'max_depth': 3}}}},
    )
    self.assertEqual(
        _by_rule(
            lint_prose.lint_text(
                deep_md, config=depth3_cfg, use_vale=False, use_harper=False
            ),
            'nested-bullet-depth',
        ),
        [],
    )
    depth4 = _by_rule(
        lint_prose.lint_text(
            deep_md + '      - L4\n',
            config=depth3_cfg,
            use_vale=False,
            use_harper=False,
        ),
        'nested-bullet-depth',
    )
    self.assertEqual(
        [(finding.line, finding.severity) for finding in depth4],
        [(4, 'warning')],
    )

  def test_footnote_integrity_valid_human_doc(self):
    valid = (
        'First claim[^a] stands alone.\n\n'
        '[^a]: Supported by second note[^b].\n'
        '[^b]: Chain reference counts as used.\n'
        '[linkref]: https://example.com/docs\n'
    )
    result = lint_prose.lint_text(
        valid, profile='human-doc', use_vale=False, use_harper=False
    )
    self.assertEqual(_by_rule(result, 'footnote-integrity'), [])

  def test_footnote_integrity_flags_duplicate_missing_and_orphan(self):
    broken = (
        'Repeat[^dup] and again[^dup] plus missing[^undef].\n\n'
        '[^dup]: First def.\n'
        '[^dup]: Second def.\n'
        '[^orphan]: Never cited.\n'
    )
    result = lint_prose.lint_text(
        broken, profile='human-doc', use_vale=False, use_harper=False
    )
    findings = _by_rule(result, 'footnote-integrity')
    self.assertEqual(
        [(finding.match, finding.line) for finding in findings],
        [
            ('[^dup]', 1),
            ('[^undef]', 1),
            ('[^dup]:', 4),
            ('[^orphan]:', 5),
        ],
    )
    self.assertIn('Duplicate footnote reference', findings[0].message)
    self.assertIn('has no definition', findings[1].message)
    self.assertIn('Duplicate footnote definition', findings[2].message)
    self.assertIn('Orphaned footnote definition', findings[3].message)

  def test_footnote_integrity_banned_on_bug_and_cl_desc(self):
    doc = 'Summary with note[^1].\n\n[^1]: Detail.\n'
    for profile in ('bug', 'cl-desc'):
      with self.subTest(profile=profile):
        result = lint_prose.lint_text(
            doc, profile=profile, use_vale=False, use_harper=False
        )
        findings = _by_rule(result, 'footnote-integrity')
        self.assertEqual(
            [(finding.match, finding.line) for finding in findings],
            [('[^1]', 1), ('[^1]:', 3)],
        )


class DetailsLayerTest(unittest.TestCase):

  def test_details_layer_accepts_well_formed_blocks_and_tables(self):
    clean = (
        '<details open>\n\n'
        '<summary>Reproduction details</summary>\n\n'
        'Many `one` `two` `three` tokens are allowed inside details.\n\n'
        '</details>\n\n'
        'Above fold allows one `FLAG_NAME` token.\n\n'
        '| Col | Token |\n'
        '| --- | --- |\n'
        '| A | `t1` and `t2` and `t3` |\n\n'
        '<details>\n\n'
        '<summary>Second block</summary>\n\n'
        'Body text.\n\n'
        '</details>\n'
    )
    result = lint_prose.lint_text(
        clean, profile='bug', use_vale=False, use_harper=False
    )
    self.assertEqual(_by_rule(result, 'details-layer'), [])

  def test_details_layer_flags_spacing_markup_and_above_fold_cap(self):
    bad = (
        'Summary mentions `first_token` and `second_token` above fold.\n'
        '<details>\n'
        '<summary>Bad **bold** & `code`</summary>\n'
        'No blank lines.\n'
        '</details>\n'
        'Trailing line without blank.\n'
    )
    result = lint_prose.lint_text(
        bad, profile='bug', use_vale=False, use_harper=False
    )
    messages = '\n'.join(
        finding.message for finding in _by_rule(result, 'details-layer')
    )
    self.assertIn('above <details>', messages)
    self.assertIn('<summary> must be plain text', messages)
    self.assertIn('before <details>', messages)
    self.assertIn('after <details>', messages)
    self.assertIn('before </details>', messages)
    self.assertIn('after </details>', messages)

  def test_details_layer_ignores_html_comment_before_details(self):
    # Comment line before <details> is blank once uncommented.
    doc = (
        'Summary above fold.\n\n'
        '<!-- note -->\n'
        '<details>\n\n'
        '<summary>Logs</summary>\n\n'
        'Details text.\n\n'
        '</details>\n'
    )
    result = lint_prose.lint_text(
        doc, profile='bug', use_vale=False, use_harper=False
    )
    self.assertEqual(_by_rule(result, 'details-layer'), [])

  def test_details_layer_flags_code_only_summary_and_ignores_code_tag(self):
    doc = (
        'Use `<details><summary>` when folding.\n\n'
        '<details>\n\n'
        '<summary>See `flag_name`</summary>\n\n'
        'Body.\n\n'
        '</details>\n'
    )
    result = lint_prose.lint_text(
        doc, profile='bug', use_vale=False, use_harper=False
    )
    findings = _by_rule(result, 'details-layer')
    self.assertEqual(len(findings), 1)
    self.assertIn('<summary> must be plain text', findings[0].message)


class ClHygieneAndRequiredFooterTest(unittest.TestCase):

  def test_clean_cl_description_with_trailers_and_markdown_tag(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    cl_text = (
        'Update scheduler retry budget\n\n'
        'Caps exponential backoff at 30 seconds.\n\n'
        '```text\n'
        'hits=10\n'
        '```\n\n'
        'TRAILER: src/a -> src/b\n'
        '  # Ignored comment line with indented bullet\n'
        '  - not a nested bullet\n'
        'MARKDOWN=true\n'
        'TAG=ok\n\n\n'
    )
    result = lint_prose.lint_text(
        cl_text,
        profile='cl-desc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(result.findings, ())
    self.assertTrue(result.ok)

  def test_cl_hygiene_subject_headers_and_markdown_tag_violations(self):
    bad = (
        'Fix `foo` in worker loop with a very long subject line that '
        'exceeds seventy-two characters.\n\n'
        '## What?\n\n'
        '- Top bullet\n'
        '  - Nested bullet\n\n'
        'See [guide](https://example.org/guide) and `bar`.\n'
    )
    result = lint_prose.lint_text(
        bad, profile='cl-desc', use_vale=False, use_harper=False
    )
    messages = '\n'.join(
        finding.message for finding in _by_rule(result, 'cl-hygiene')
    )
    self.assertIn('without backticks', messages)
    self.assertIn('trailing period', messages)
    self.assertIn('72', messages)
    self.assertIn('What?', messages)
    self.assertIn('Nested bullets', messages)
    self.assertIn('MARKDOWN=true', messages)

  def test_cl_hygiene_flags_all_already_indented_first_bullets(self):
    # Indented first bullet must not become base_indent.
    doc = (
        'Update worker queue\n\n'
        '  - First indented bullet\n'
        '  - Second indented bullet\n'
    )
    result = lint_prose.lint_text(
        doc, profile='cl-desc', use_vale=False, use_harper=False
    )
    nested = [
        finding.line
        for finding in _by_rule(result, 'cl-hygiene')
        if 'Nested bullets' in finding.message
    ]
    self.assertEqual(nested, [3, 4])

  def test_cl_required_footer_emits_stable_rule_id(self):
    # Missing required footer emits the dedicated 'cl-required-footer' rule ID.
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    bad_cl = 'Update scheduler\n\nTAG=ok\n\nBody text after tag.\n'
    result = lint_prose.lint_text(
        bad_cl,
        profile='cl-desc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    footer_findings = _by_rule(result, 'cl-required-footer')
    self.assertEqual(len(footer_findings), 1)
    self.assertEqual(footer_findings[0].severity, 'error')
    self.assertTrue(footer_findings[0].non_overridable)
    self.assertEqual(footer_findings[0].match, 'TAG=ok')

  def test_cl_required_footer_cannot_be_suppressed_by_inline_directives(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    cases = (
        (
            'disable',
            'Update scheduler\n\n<!-- lint-prose: disable -->\nBody.\n',
        ),
        ('keep', 'Update scheduler\n\n<!-- keep -->\nBody.\n<!-- /keep -->\n'),
    )
    for name, cl_text in cases:
      for safety_only in (False, True):
        with self.subTest(directive=name, safety_only=safety_only):
          result = lint_prose.lint_text(
              cl_text,
              profile='cl-desc',
              safety_only=safety_only,
              use_vale=False,
              use_harper=False,
              config=compiled,
          )
          self.assertFalse(result.ok)
          footer_findings = _by_rule(result, 'cl-required-footer')
          self.assertEqual(len(footer_findings), 1)
          self.assertTrue(footer_findings[0].non_overridable)

  def test_cl_required_footer_runs_in_safety_only_without_cl_hygiene(self):
    # safety_only on cl-desc checks required footers without running cl-hygiene.
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    bad_cl = 'Fix `code` in subject.\n\n## What?\n\nBody text.\n'
    result = lint_prose.lint_text(
        bad_cl,
        profile='cl-desc',
        safety_only=True,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(_rules(result), ['cl-required-footer'])
    self.assertEqual(_by_rule(result, 'cl-hygiene'), [])


class SafetyDirectivesAndOrgTest(unittest.TestCase):

  def test_base_safety_patterns_full_mode(self):
    doc = (
        'Certainly! Here is the answer.\n\n'
        'See [ref](https://example.org/?utm_source=chatgpt.com) and '
        'oaicite:1 plus <span class="sidenote">note</span>.\n\n'
        'I hope this helps. Let me know if you have any more questions.\n'
        'Let me know if Friday works for our sync.\n'
    )
    full = lint_prose.lint_text(doc, use_vale=False, use_harper=False)
    self.assertIn('ai-citation-leak', _rules(full))
    self.assertIn('ai-url-leak', _rules(full))
    self.assertIn('tufte-html-leak', _rules(full))
    self.assertIn('chatbot-residue', _rules(full))
    self.assertIn('chatbot-opener', _rules(full))
    self.assertEqual(len(_by_rule(full, 'chatbot-residue')), 2)

  def test_safety_only_mode_filters_to_non_overridable_only(self):
    doc = 'Certainly! Here is the answer.\n\nI hope this helps.\n'
    safety = lint_prose.lint_text(doc, safety_only=True)
    self.assertEqual(safety.backends, ('structural',))
    self.assertEqual(dict(safety.skipped_backends), {})
    self.assertEqual(_rules(safety), ['chatbot-residue'])
    self.assertTrue(safety.findings[0].non_overridable)

  def test_overlay_shortlinks_dismissive_triage_and_channel_fences(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    bug_doc = (
        'See short/my-doc and short/12345 and repo/docs/guide.md.\n'
        'Also see `docs/guide.md` and https://example.org/docs/guide.md.\n'
        'Bad paths: docs/pkg/server.py and docs/guide.md.\n'
        'Also `staging` and `ref/42` vs `--env=staging` and `staging_db`.\n'
        'Non-trivial change, not a trivial bug.\n\n'
        '<details>\n\n'
        '<summary>Agent details</summary>\n\n'
        'Link [spec](https://example.org/internal-spec.md) and trivial.\n'
        'Inside details: docs/inside/details.py stays exempt.\n\n'
        '</details>\n'
    )
    result = lint_prose.lint_text(
        bug_doc,
        profile='bug',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [finding.match for finding in _by_rule(result, 'shortlink-collisions')],
        ['docs/pkg/server.py', 'docs/guide.md'],
    )
    self.assertEqual(
        [finding.match for finding in _by_rule(result, 'backticked-prose')],
        ['staging', 'ref/42'],
    )
    dismissive = _by_rule(result, 'dismissive-triage')
    self.assertEqual([finding.line for finding in dismissive], [5])
    self.assertEqual(_by_rule(result, 'internal-spec-leak'), [])

    above_fold = lint_prose.lint_text(
        'See [spec](https://example.org/internal-spec.md).\n',
        profile='bug',
        safety_only=True,
        config=compiled,
    )
    self.assertIn('internal-spec-leak', _rules(above_fold))

  def test_shortlink_collisions_empty_or_null_profiles_disable_rule(self):
    base = _load_base_data()
    configs = (
        (
            'empty_in_base',
            config.parse_config({
                **base,
                'shortlink_collision_prefixes': ['docs/'],
                'shortlink_collision_profiles': [],
            }),
        ),
        (
            'null_in_overlay',
            config.parse_config(
                base,
                {
                    'shortlink_collision_prefixes': ['docs/'],
                    'shortlink_collision_profiles': None,
                },
            ),
        ),
    )
    for name, compiled in configs:
      with self.subTest(case=name):
        shortlinks = compiled.shortlink_collisions
        if shortlinks is None:
          self.fail('Expected compiled shortlink_collisions config')
        self.assertEqual(shortlinks.profiles, frozenset())
        for profile in ('bug', 'human-doc', 'cl-desc'):
          result = lint_prose.lint_text(
              'See docs/pkg/server.py in text.\n',
              profile=profile,
              use_vale=False,
              use_harper=False,
              config=compiled,
          )
          self.assertEqual(_by_rule(result, 'shortlink-collisions'), [])

  def test_non_for_agents_scope_allows_for_agents_and_resumes_after_sibling(
      self,
  ):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    doc = (
        '# Guide\n\n'
        'Plain summary.\n\n'
        '## For agents\n\n'
        'See https://example.org/internal-spec.md for details.\n\n'
        '## Next section\n\n'
        'Leaked https://example.org/internal-spec.md outside agents.\n'
    )
    result = lint_prose.lint_text(
        doc,
        profile='human-doc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    leaks = _by_rule(result, 'internal-spec-leak')
    self.assertEqual(
        [(finding.line, finding.rule) for finding in leaks],
        [
            (11, 'internal-spec-leak'),
        ],
    )

  def test_disable_next_line_and_selective_enable_directives(self):
    doc_text = (
        '<!-- lint-prose: disable-next-line [em-dash] -->\n'
        'Suppressed — em-dash on line 2.\n'
        'Active — em-dash on line 3.\n\n'
        '<!-- lint-prose: disable [em-dash, typography] -->\n'
        'Both suppressed — and \u201cquoted\u201d on line 6.\n'
        '<!-- lint-prose: enable em-dash -->\n'
        'Re-enabled — but \u201cquoted\u201d stays off on line 8.\n'
    )
    result = lint_prose.lint_text(doc_text, use_vale=False, use_harper=False)
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(3, 'em-dash'), (8, 'em-dash')],
    )

  def test_inline_directives_filter_overridable_python_and_vale_findings(self):
    doc_text = (
        '<!-- keep -->\n'
        'Text with — dash. I hope this helps.\n'
        '<!-- /keep -->\n\n'
        '<!-- lint-prose: disable [em-dash, cashpw.Slop] -->\n'
        'Text with — dash.\n'
        '<!-- lint-prose: enable -->\n\n'
        '<!-- vale off -->\n'
        'Text with — dash.\n'
        '<!-- vale on -->\n'
    )
    doc = lint_prose.mask_markdown(doc_text)
    compiled = config.parse_config(_load_base_data())
    structural = engine.lint_document(doc, compiled, profile='human-doc')
    synthetic_vale = (
        models.Finding(
            '<stdin>', 2, 1, 'cashpw.Slop', 'warning', 'vale', 'x', 'm'
        ),
        models.Finding(
            '<stdin>', 6, 1, 'cashpw.Slop', 'warning', 'vale', 'x', 'm'
        ),
        models.Finding(
            '<stdin>', 10, 1, 'cashpw.Slop', 'warning', 'vale', 'x', 'm'
        ),
    )
    combined = structural + engine.filter_suppressed(synthetic_vale, doc)
    line_2 = [finding.rule for finding in combined if finding.line == 2]
    line_6 = [finding.rule for finding in combined if finding.line == 6]
    line_10 = [finding.rule for finding in combined if finding.line == 10]
    self.assertEqual(line_2, ['chatbot-residue'])
    self.assertEqual(line_6, [])
    self.assertEqual(line_10, ['em-dash'])

  def test_org_file_runs_structural_checks_and_masks_src_blocks(self):
    org_doc = (
        '* Heading with *stars* and =verbatim=\n\n'
        '#+BEGIN_SRC python\n'
        'x = "— foo---bar"\n'
        '#+END_SRC\n\n'
        'Prose with https://example.org/?utm_source=openai and foo---bar.\n'
        'Stray nbsp\u00a0here and Unicode — dash.\n'
    )
    result = lint_prose.lint_text(
        org_doc, filename='notes.org', use_vale=False, use_harper=False
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [
            (7, 'ai-url-leak'),
            (7, 'em-dash'),
            (8, 'typography'),
            (8, 'em-dash'),
        ],
    )
    self.assertEqual(
        [finding for finding in result.findings if finding.line == 4], []
    )

  def test_org_file_runs_all_pattern_scopes_outside_src_blocks(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    org_doc = (
        '* Notes\n\n'
        '#+BEGIN_SRC text\n'
        'I hope this helps. This is trivial.\n'
        '#+END_SRC\n\n'
        'I hope this helps. This bug is trivial.\n'
    )
    result = lint_prose.lint_text(
        org_doc,
        filename='notes.org',
        profile='bug',
        safety_only=True,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(7, 'chatbot-residue'), (7, 'dismissive-triage')],
    )


class OrgModeParityTest(unittest.TestCase):

  def test_drawers_use_end_lookahead_and_mask_non_property_drawers(self):
    org_text = (
        ':PROPERTIES:\n'
        ':ID: 1234-5678\n'
        ':END:\n'
        ':LOGBOOK:\n'
        '- Note with — em-dash\n'
        ':END:\n'
        ':REVIEW_DATA:\n'
        'foo---bar\n'
        ':END:\n'
        '* Heading\n'
        ':unclosed:\n'
        'Active — em-dash after unclosed colon token.\n'
        '* Next heading\n'
        ':END:\n'
    )
    doc = mask_org.mask_org(org_text, filename='doc.org')
    for idx in range(9):
      self.assertTrue(bool(doc.zones[idx] & models.LineZone.FRONTMATTER))
      self.assertEqual(doc.prose_lines[idx].strip(), '')
    self.assertFalse(bool(doc.zones[10] & models.LineZone.FRONTMATTER))
    self.assertFalse(bool(doc.zones[11] & models.LineZone.FRONTMATTER))

    result = lint_prose.lint_text(
        org_text, filename='doc.org', use_vale=False, use_harper=False
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(12, 'em-dash')],
    )

  def test_exact_block_names_dynamic_quote_wrappers_and_fixed_width(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    org_text = (
        '#+BEGIN_SRC org\n'
        '#+END_EXAMPLE\n'
        'Still inside SRC — ignored.\n'
        '#+END_SRC\n'
        '#+begin_comment\n'
        'Comment — ignored and internal-spec.md ignored.\n'
        '#+end_comment\n'
        '#+begin_export html\n'
        'Export — ignored.\n'
        '#+end_export\n'
        '#+BEGIN: clocktable :scope file\n'
        '| Col | — |\n'
        '#+END:\n'
        '#+RESULTS:\n'
        ': fixed — output\n'
        '#+begin_quote\n'
        'Verbatim — quote with internal-spec.md leak.\n'
        '#+end_quote\n'
        '#+begin_sidenote\n'
        'Sidenote prose — still linted.\n'
        '#+end_sidenote\n'
    )
    doc = mask_org.mask_org(org_text, filename='doc.org')
    self.assertTrue(bool(doc.zones[2] & models.LineZone.FENCE))
    self.assertTrue(bool(doc.zones[5] & models.LineZone.FENCE))
    self.assertTrue(bool(doc.zones[8] & models.LineZone.FENCE))
    self.assertTrue(bool(doc.zones[11] & models.LineZone.FENCE))
    self.assertTrue(bool(doc.zones[14] & models.LineZone.FENCE))
    self.assertTrue(bool(doc.zones[16] & models.LineZone.QUOTE))
    self.assertEqual(doc.prose_lines[16].strip(), '')
    self.assertIn('internal-spec.md', doc.uncommented_lines[16])
    self.assertTrue(bool(doc.zones[18] & models.LineZone.FRONTMATTER))
    self.assertFalse(bool(doc.zones[19] & models.NON_PROSE))

    result = lint_prose.lint_text(
        org_text,
        filename='doc.org',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(17, 'internal-spec-leak'), (20, 'em-dash')],
    )

  def test_org_keywords_title_subtitle_and_top_metadata_density_exemption(self):
    org_text = (
        '#+title: Design — Title\n'
        '#+subtitle: Subtitle\n'
        '#+author: @author\n'
        '#+tblfm: $2=vsum(@I..@II)\n'
        '#+hugo_custom_front_matter: :slug "foo---bar"\n\n'
        '#+begin_comment\n'
        'Template instructions.\n'
        '#+end_comment\n\n'
        '- Status: =draft= | =review= | =current= | =needs update= | '
        '=obsolete=\n'
        '- Tracking: =<issue-id>=\n\n'
        '* Summary\n\n'
        'Plain body prose with enough words to exceed twenty words so body '
        'density runs without counting top metadata status tokens at all.\n'
    )
    doc = mask_org.mask_org(org_text, filename='design.org')
    self.assertEqual(doc.zones[0], models.LineZone.NONE)
    self.assertTrue(bool(doc.zones[2] & models.LineZone.FRONTMATTER))
    self.assertTrue(bool(doc.zones[3] & models.LineZone.FRONTMATTER))
    self.assertTrue(bool(doc.zones[4] & models.LineZone.FRONTMATTER))
    self.assertTrue(bool(doc.zones[10] & models.LineZone.TOP_METADATA))
    self.assertTrue(bool(doc.zones[11] & models.LineZone.TOP_METADATA))

    result = lint_prose.lint_text(
        org_text, filename='design.org', use_vale=False, use_harper=False
    )
    self.assertEqual(
        [
            (finding.line, finding.col, finding.rule)
            for finding in result.findings
        ],
        [(1, 17, 'em-dash')],
    )

    md_top_meta = (
        '# Design Doc\n\n'
        '- Status: `draft` | `review` | `current` | `obsolete`\n\n'
        '## Summary\n\n'
        'Plain prose body with twenty plus ordinary English words and zero '
        'inline code spans anywhere inside this paragraph body.\n'
    )
    md_result = lint_prose.lint_text(
        md_top_meta, use_vale=False, use_harper=False
    )
    self.assertEqual(_by_rule(md_result, 'backtick-density'), [])

  def test_org_inline_verbatim_code_links_citations_tables_and_hr(self):
    org_text = (
        '* Overview\n\n'
        'Ranges ~10% to ~20% and ~51k at ~18% stay plain.\n'
        'Flags --flag=1 --bar=2 and ==not_code== and = spaced = stay plain.\n'
        'Spans =T1=-=T7= and (=--flag=value=) and =[[url][desc]]= parse.\n'
        'Link [[https://example.org/?q=term:Foo][=Symbol=]] and '
        '[[https://example.org/a\\[1\\]][Title [1]]] and '
        '[[id:uuid-1234][think]] and [[https://example.org/bare]].\n'
        'Cite [cite:@smith2024] and [cite/t:@jones2025] stay masked.\n\n'
        '| Metric | Value | Notes |\n'
        '|--------+-------+-------|\n'
        '| =a=    | ---   | =HTTP 403= and ~b~ and =c= |\n\n'
        '-----\n'
    )
    doc = mask_org.mask_org(org_text, filename='doc.org')
    self.assertEqual(
        [span.content for span in doc.code_spans],
        [
            'T1',
            'T7',
            '--flag=value',
            '[[url][desc]]',
            'Symbol',
            'a',
            'HTTP 403',
            'b',
            'c',
        ],
    )
    self.assertEqual(
        [dest.url for dest in doc.link_dests],
        [
            'https://example.org/?q=term:Foo',
            r'https://example.org/a\[1\]',
            'id:uuid-1234',
            'https://example.org/bare',
        ],
    )
    self.assertNotIn('uuid-1234', doc.prose_lines[5])
    self.assertIn('Title [1]', doc.prose_lines[5])
    self.assertNotIn('smith2024', doc.prose_lines[6])
    self.assertTrue(bool(doc.zones[8] & models.LineZone.TABLE))
    self.assertEqual(doc.prose_lines[9].strip(), '')
    self.assertTrue(bool(doc.zones[12] & models.LineZone.HORIZONTAL_RULE))

    result = lint_prose.lint_text(
        org_text, filename='doc.org', use_vale=False, use_harper=False
    )
    self.assertEqual(_by_rule(result, 'em-dash'), [])
    self.assertEqual(
        [
            (finding.line, finding.match)
            for finding in _by_rule(result, 'backticked-prose')
        ],
        [(11, 'HTTP 403')],
    )

  def test_org_level1_sections_appendix_for_agents_and_noexport(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    org_text = (
        '* TODO [#A] 1. Appendix :work:\n\n'
        'Symbols =a=, =b=, =c=, and =d= stay exempt.\n\n'
        '* For agents\n\n'
        'Allowed https://example.org/internal-spec.md under For agents.\n\n'
        '* Flashcards :noexport:\n\n'
        'Skipped — em-dash, =HTTP 403=, and [fn:missing].\n\n'
        '** Nested :noexport:\n\n'
        'Still skipped — nested.\n\n'
        '** Still inside outer noexport\n\n'
        'Still skipped — sibling under outer noexport.\n\n'
        '* Visible section\n\n'
        'Leaked https://example.org/internal-spec.md and =x=, =y=, =z=.\n'
    )
    doc = mask_org.mask_org(org_text, filename='doc.org')
    self.assertTrue(bool(doc.zones[2] & models.LineZone.APPENDIX))
    self.assertTrue(bool(doc.zones[6] & models.LineZone.FOR_AGENTS))
    self.assertTrue(bool(doc.zones[10] & models.LineZone.NOEXPORT))
    self.assertTrue(bool(doc.zones[18] & models.LineZone.NOEXPORT))
    self.assertFalse(bool(doc.zones[20] & models.LineZone.NOEXPORT))

    result = lint_prose.lint_text(
        org_text,
        filename='doc.org',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(23, 'internal-spec-leak'), (23, 'backtick-density')],
    )

  def test_org_typography_bold_colon_wall_footnotes_and_shortlinks(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    org_text = (
        '* \U0001F680 Rocket heading\n'
        '** TODO [#A] \u2705 Task heading\n'
        '- [-] \u2705 Checkbox item\n\n'
        '- *One:* First item.\n'
        '- *Two*: Second item.\n'
        '- **Three:** Third item.\n'
        '- *Four:* Fourth item.\n\n'
        '*This entire paragraph is wrapped in Org bold.*\n\n'
        'Repeat[fn:dup] and again[fn:dup], missing[fn:undef], '
        'inline[fn::self contained], named[fn:inline:body].\n\n'
        '* Footnotes\n\n'
        '[fn:dup] First def.\n'
        '[fn:dup] Second def.\n'
        '[fn:orphan] Never cited.\n'
    )
    result = lint_prose.lint_text(
        org_text,
        filename='doc.org',
        profile='human-doc',
        use_vale=False,
        use_harper=False,
    )
    typo = [
        (finding.line, finding.match)
        for finding in _by_rule(result, 'typography')
    ]
    self.assertEqual(typo, [(1, '\U0001F680'), (2, '\u2705'), (3, '\u2705')])
    walls = [
        (finding.line, finding.severity)
        for finding in _by_rule(result, 'bold-colon-wall')
    ]
    self.assertEqual(walls, [(5, 'error'), (10, 'warning')])
    fns = [
        (finding.line, finding.match)
        for finding in _by_rule(result, 'footnote-integrity')
    ]
    self.assertEqual(
        fns,
        [
            (12, '[fn:dup]'),
            (12, '[fn:undef]'),
            (17, '[fn:dup]'),
            (18, '[fn:orphan]'),
        ],
    )

    bug_org = 'See docs/pkg/server.py and note[fn:1] plus [fn::inline].\n'
    bug_result = lint_prose.lint_text(
        bug_org,
        filename='bug.org',
        profile='bug',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        _rules(bug_result),
        ['shortlink-collisions', 'footnote-integrity', 'footnote-integrity'],
    )
    self.assertEqual(_by_rule(bug_result, 'details-layer'), [])

  def test_org_comment_directives_and_prepare_vale_input(self):
    org_text = (
        '#+title: Keep This Title\n'
        '#+author: Jane\n'
        ':LOGBOOK:\n'
        'Clocked — noise\n'
        ':END:\n'
        '#+begin_comment\n'
        'Comment block noise.\n'
        '#+end_comment\n'
        '#+begin_export html\n'
        'Export noise.\n'
        '#+end_export\n'
        '#+begin_quote\n'
        'Quote noise.\n'
        '#+end_quote\n'
        '* Hidden :noexport:\n'
        'Noexport noise.\n'
        '* Visible\n'
        '# lint-prose: disable-next-line [em-dash]\n'
        'Suppressed — line.\n'
        '# keep\n'
        'Kept — dash. I hope this helps.\n'
        '# /keep\n'
        '# vale off\n'
        'Vale off — dash.\n'
        '# vale on\n'
    )
    doc = mask_org.mask_org(org_text, filename='doc.org')
    vale_in = engine.prepare_vale_input(doc).split('\n')
    self.assertEqual(len(vale_in), len(doc.source_lines))
    self.assertEqual(vale_in[0], '#+title: Keep This Title')
    for blank_idx in (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15):
      self.assertEqual(vale_in[blank_idx], '', msg=f'line {blank_idx + 1}')
    self.assertEqual(vale_in[16], '* Visible')
    self.assertEqual(vale_in[22], '# vale off')

    compiled = config.parse_config(_load_base_data())
    structural = engine.lint_document(doc, compiled, profile='human-doc')
    synthetic_vale = (
        models.Finding(
            'doc.org', 21, 1, 'cashpw.Slop', 'warning', 'vale', 'x', 'm'
        ),
        models.Finding(
            'doc.org', 24, 1, 'cashpw.Slop', 'warning', 'vale', 'x', 'm'
        ),
    )
    combined = structural + engine.filter_suppressed(synthetic_vale, doc)
    self.assertEqual(
        [(finding.line, finding.rule) for finding in combined],
        [(21, 'chatbot-residue'), (24, 'em-dash')],
    )


class EmailCommitAndCliFlagsTest(unittest.TestCase):

  def test_mask_email_masks_headers_mml_quotes_and_signature(self):
    email_text = (
        'From: Alice <alice@example.com>\n'
        'To: Bob <bob@example.com>,\n'
        ' Carol <carol@example.com>\n'
        'Subject: Re: Utilize — robust synergy\n'
        '--text follows this line--\n'
        'Hi Bob,\n\n'
        '> We should leverage — synergy and `HTTP 403`.\n'
        '> Second quoted line.\n\n'
        '<#secure method=pgpmime mode=sign>\n'
        '<#part type="application/pdf" filename="/tmp/a.pdf">\n'
        '<#/part>\n\n'
        'Reply body with — dash.\n\n'
        '-- \n'
        'Alice — Signature\n'
    )
    doc = mask_inline.mask_email(email_text, filename='*unsent mail*')
    self.assertEqual(doc.syntax, 'email')
    self.assertEqual(
        [len(line) for line in doc.prose_lines],
        [len(line) for line in doc.source_lines],
    )
    self.assertEqual(
        [len(line) for line in doc.uncommented_lines],
        [len(line) for line in doc.source_lines],
    )
    vale_lines = engine.prepare_vale_input(doc).split('\n')
    self.assertEqual(len(vale_lines), len(doc.source_lines))
    for blank_idx in (0, 1, 2, 3, 4, 7, 8, 10, 11, 12, 16, 17):
      self.assertEqual(vale_lines[blank_idx], '', msg=f'line {blank_idx + 1}')
    self.assertEqual(vale_lines[14], 'Reply body with — dash.')

    result = lint_prose.lint_text(
        email_text,
        filename='*unsent mail*',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(15, 'em-dash')],
    )

  def test_mask_email_preserves_headerless_note_colon_body(self):
    body_only = 'Note: keep this — dash.\nSecond line.\n'
    result = lint_prose.lint_text(
        body_only,
        filename='draft',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(1, 'em-dash')],
    )

  def test_mask_email_blank_line_headers_and_quote_safety_parity(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())

    single_known = 'Subject: Re: Utilize — synergy\n\nBody with — dash.\n'
    known_doc = mask_inline.mask_email(single_known, filename='draft')
    self.assertTrue(bool(known_doc.zones[0] & models.LineZone.FRONTMATTER))
    known_result = lint_prose.lint_text(
        single_known,
        filename='draft',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in known_result.findings],
        [(3, 'em-dash')],
    )

    two_headers = (
        'X-Thread: Alpha — one\nX-Tag: Beta — two\n\nBody with — dash.\n'
    )
    two_doc = mask_inline.mask_email(two_headers, filename='draft')
    self.assertTrue(bool(two_doc.zones[0] & models.LineZone.FRONTMATTER))
    self.assertTrue(bool(two_doc.zones[1] & models.LineZone.FRONTMATTER))
    two_result = lint_prose.lint_text(
        two_headers,
        filename='draft',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in two_result.findings],
        [(4, 'em-dash')],
    )

    single_unknown_blank = 'Note: keep this — dash.\n\nSecond paragraph.\n'
    unknown_doc = mask_inline.mask_email(single_unknown_blank, filename='draft')
    self.assertEqual(unknown_doc.zones[0], models.LineZone.NONE)
    unknown_result = lint_prose.lint_text(
        single_unknown_blank,
        filename='draft',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in unknown_result.findings],
        [(1, 'em-dash')],
    )

    quoted_leak = (
        'From: Alice <alice@example.com>\n'
        '--text follows this line--\n'
        '> Verbatim — quote with internal-spec.md leak.\n\n'
        'Clean reply body.\n'
    )
    quoted_doc = mask_inline.mask_email(quoted_leak, filename='*unsent mail*')
    self.assertTrue(bool(quoted_doc.zones[2] & models.LineZone.QUOTE))
    self.assertEqual(quoted_doc.prose_lines[2].strip(), '')
    self.assertIn('internal-spec.md', quoted_doc.uncommented_lines[2])
    self.assertEqual(engine.prepare_vale_input(quoted_doc).split('\n')[2], '')
    quoted_result = lint_prose.lint_text(
        quoted_leak,
        filename='*unsent mail*',
        syntax='email',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in quoted_result.findings],
        [(3, 'internal-spec-leak')],
    )

  def test_mask_email_tracks_fenced_code_blocks(self):
    email_text = (
        'From: Alice <alice@example.com>\n'
        '--text follows this line--\n'
        'Check this SQL:\n\n'
        '```sql\n'
        '-- \n'
        '> not a quoted reply\n'
        '<#part type="text/plain">\n'
        'SELECT 1;\n'
        '```\n\n'
        'Trailing prose with — dash.\n\n'
        '-- \n'
        'Alice — Signature\n'
    )
    doc = mask_inline.mask_email(email_text, filename='*unsent mail*')
    for fence_idx in range(4, 10):
      self.assertTrue(
          bool(doc.zones[fence_idx] & models.LineZone.FENCE),
          msg=f'line {fence_idx + 1}',
      )
      self.assertFalse(bool(doc.zones[fence_idx] & models.LineZone.FRONTMATTER))
      self.assertFalse(bool(doc.zones[fence_idx] & models.LineZone.QUOTE))
    self.assertEqual(doc.zones[11], models.LineZone.NONE)
    self.assertTrue(bool(doc.zones[13] & models.LineZone.FRONTMATTER))
    self.assertTrue(bool(doc.zones[14] & models.LineZone.FRONTMATTER))
    vale_lines = engine.prepare_vale_input(doc).split('\n')
    self.assertEqual(vale_lines[11], 'Trailing prose with — dash.')
    self.assertEqual(vale_lines[13], '')
    self.assertEqual(vale_lines[14], '')

    result = lint_prose.lint_text(
        email_text,
        filename='*unsent mail*',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(12, 'em-dash')],
    )

  def test_premasked_quote_and_frontmatter_guard_markdown_syntax(self):
    quoted_markdown = (
        '---\n'
        '> <!-- lint-prose: disable -->\n'
        '> <!-- unclosed comment\n'
        '> ---\n\n'
        'Active prose with — dash.\n'
        '---\n'
    )
    quoted_result = lint_prose.lint_text(
        quoted_markdown,
        filename='draft',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in quoted_result.findings],
        [(6, 'em-dash')],
    )

    folded_header = (
        'From: Alice <alice@example.com>\n'
        'Subject: Example\n'
        '  ```python\n'
        '  <!-- lint-prose: disable -->\n'
        '  <!-- unclosed comment\n'
        '--text follows this line--\n'
        'Active prose with — dash.\n'
    )
    header_result = lint_prose.lint_text(
        folded_header,
        filename='draft',
        syntax='email',
        use_vale=False,
        use_harper=False,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in header_result.findings],
        [(7, 'em-dash')],
    )

    source = mask_blocks.build_source_document('Line one.\n')
    with self.assertRaisesRegex(ValueError, 'argument 2 is longer'):
      mask_blocks.mask_block_structures(
          source,
          initial_zones=(models.LineZone.NONE, models.LineZone.NONE),
      )

  def test_commit_syntax_masks_jj_hash_comments_and_scissor_diff(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    jj_commit = (
        'Update parser masks\n\n'
        'Handles Org and commit comments cleanly.\n\n'
        'TAG=ok\n\n'
        'JJ: This commit contains the following changes:\n'
        'JJ:     M foo---bar.py — ignored\n'
    )
    jj_result = lint_prose.lint_text(
        jj_commit,
        filename='edit.jjdescription',
        profile='cl-desc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(jj_result.findings, ())

    git_commit = (
        'Fix retry jitter\n\n'
        '## What?\n\n'
        'Caps backoff at 30 seconds.\n\n'
        '# Please enter the commit message for your changes.\n'
        '#   modified: foo---bar.py\n'
        '# ------------------------ >8 ------------------------\n'
        'diff --git a/foo.py b/foo.py\n'
        '--- a/foo.py\n'
        '-old — line\n'
    )
    doc_git = mask_inline.mask_commit(git_commit, filename='COMMIT_EDITMSG')
    self.assertEqual(doc_git.syntax, 'commit')
    self.assertEqual(
        [len(line) for line in doc_git.prose_lines],
        [len(line) for line in doc_git.source_lines],
    )
    vale_lines = engine.prepare_vale_input(doc_git).split('\n')
    self.assertEqual(vale_lines[0], 'Fix retry jitter')
    self.assertEqual(vale_lines[2], '## What?')
    for blank_idx in range(6, len(vale_lines)):
      self.assertEqual(vale_lines[blank_idx], '')

    git_cl_result = lint_prose.lint_text(
        git_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        require_footers=False,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in git_cl_result.findings],
        [(3, 'cl-hygiene')],
    )

  def test_commit_fenced_comments_and_markdown_cl_desc_hash_lines(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    fenced_commit = (
        'Update commit parser\n\n'
        'Example block:\n\n'
        '```text\n'
        '# comment inside fence\n'
        'JJ: draft inside fence\n'
        '# ------------------------ >8 ------------------------\n'
        'still inside fence\n'
        '```\n\n'
        'Trailing prose with — dash.\n\n'
        'MARKDOWN=true\n'
        'TAG=ok\n'
    )
    commit_doc = mask_inline.mask_commit(
        fenced_commit, filename='COMMIT_EDITMSG'
    )
    spans_from_zones = mask_blocks.locate_cl_trailers_and_footers(
        commit_doc.source_lines,
        ('TRAILER:',),
        zones=commit_doc.zones,
        syntax='commit',
    )
    spans_fallback = mask_blocks.locate_cl_trailers_and_footers(
        commit_doc.source_lines,
        ('TRAILER:',),
        syntax='commit',
    )
    self.assertEqual(spans_from_zones, spans_fallback)
    self.assertEqual(spans_from_zones.ignored_indices, frozenset())
    self.assertEqual(
        spans_from_zones.footer_values, frozenset({'MARKDOWN=true', 'TAG=ok'})
    )
    vale_lines = engine.prepare_vale_input(
        commit_doc, cl_footer_spans=spans_from_zones
    ).split('\n')
    self.assertEqual(vale_lines[11], 'Trailing prose with — dash.')

    commit_result = lint_prose.lint_text(
        fenced_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in commit_result.findings],
        [(12, 'em-dash')],
    )

    opening_fence_commit = (
        '```text\n'
        '# ------------------------ >8 ------------------------\n'
        '```\n\n'
        'Fix `foo` in parser with a very long subject line that exceeds '
        'seventy-two characters.\n'
    )
    opening_doc = mask_inline.mask_commit(
        opening_fence_commit, filename='COMMIT_EDITMSG'
    )
    subject_findings = rules_cl.check_cl_subject(opening_doc, 72)
    self.assertEqual([finding.line for finding in subject_findings], [5, 5, 5])
    self.assertEqual(
        [finding.fix for finding in subject_findings],
        [
            'Remove backticks from line 5.',
            'Drop the trailing period on line 5.',
            'Shorten line 5 to <= 72 characters.',
        ],
    )

    markdown_cl = (
        '# Markdown heading subject.\n\n'
        'Body text.\n\n'
        'TAG=ok\n'
        '# trailing note after footer\n'
    )
    markdown_result = lint_prose.lint_text(
        markdown_cl,
        filename='<cl-desc>',
        profile='cl-desc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in markdown_result.findings],
        [(1, 'cl-hygiene'), (6, 'cl-required-footer')],
    )

  def test_empty_and_leading_comment_commit_subject_and_require_footers(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    empty_commit = '\n# Please enter commit message\nJJ:     M a.py\n'
    empty_result = lint_prose.lint_text(
        empty_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        require_footers=False,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(empty_result.findings, ())

    leading_comment = 'JJ: Draft\nFix bug.\n\nBody text.\n'
    no_footers_result = lint_prose.lint_text(
        leading_comment,
        filename='edit.jjdescription',
        profile='cl-desc',
        require_footers=False,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(
        [
            (finding.line, finding.rule)
            for finding in no_footers_result.findings
        ],
        [(2, 'cl-hygiene')],
    )
    self.assertEqual(
        no_footers_result.findings[0].fix,
        'Drop the trailing period on line 2.',
    )

    safety_no_footers_result = lint_prose.lint_text(
        leading_comment,
        filename='edit.jjdescription',
        profile='cl-desc',
        safety_only=True,
        require_footers=False,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(safety_no_footers_result.findings, ())

    safety_default_result = lint_prose.lint_text(
        leading_comment,
        filename='edit.jjdescription',
        profile='cl-desc',
        safety_only=True,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(_rules(safety_default_result), ['cl-required-footer'])
    self.assertEqual(safety_default_result.findings[0].line, 4)

  def test_cl_required_footer_line_numbers_with_trailing_and_all_ignored(self):
    compiled = config.parse_config(_load_base_data(), _synthetic_overlay_data())
    trailing_ignored_commit = (
        'Update parser masks\n\n'
        'Body prose ending on line three.\n\n'
        'JJ: This commit contains the following changes:\n'
        '# Please enter commit message\n'
        '# ------------------------ >8 ------------------------\n'
        'diff --git a/a.py b/a.py\n'
    )
    trailing_result = lint_prose.lint_text(
        trailing_ignored_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(_rules(trailing_result), ['cl-required-footer'])
    self.assertEqual(trailing_result.findings[0].line, 3)

    comment_only_commit = '# Please enter commit message\nJJ:     M a.py\n\n'
    comment_only_result = lint_prose.lint_text(
        comment_only_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        require_footers=True,
        use_vale=False,
        use_harper=False,
        config=compiled,
    )
    self.assertEqual(_rules(comment_only_result), ['cl-required-footer'])
    self.assertEqual(comment_only_result.findings[0].line, 2)

  def test_resolve_syntax_and_cli_stdin_filename_syntax_and_no_footers(self):
    self.assertEqual(engine.resolve_syntax('notes.org'), 'org')
    self.assertEqual(
        engine.resolve_syntax('/repo/.git/COMMIT_EDITMSG'), 'commit'
    )
    self.assertEqual(engine.resolve_syntax('/tmp/a.jjdescription'), 'commit')
    self.assertEqual(engine.resolve_syntax('notes.org', 'markdown'), 'markdown')
    with self.assertRaisesRegex(ValueError, 'Unknown syntax'):
      engine.resolve_syntax('notes.org', 'rst')

    org_stdin = (
        '#+begin_comment\nSkipped — dash.\n#+end_comment\nReal — dash.\n'
    )
    out = io.StringIO()
    with (
        mock.patch.object(sys, 'stdin', io.StringIO(org_stdin)),
        mock.patch.object(sys, 'stdout', out),
    ):
      rc = lint_prose.main([
          '--no-vale',
          '--no-harper',
          '--format=json',
          '--stdin-filename=buffer.org',
          '-',
      ])
    self.assertEqual(rc, 1)
    payload = json.loads(out.getvalue())
    self.assertEqual(len(payload['findings']), 1)
    self.assertEqual(payload['findings'][0]['file'], 'buffer.org')
    self.assertEqual(payload['findings'][0]['line'], 4)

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

      out_cl = io.StringIO()
      cl_stdin = io.StringIO('Update parser\n\nOk.\n')
      with (
          mock.patch.object(sys, 'stdin', cl_stdin),
          mock.patch.object(sys, 'stdout', out_cl),
      ):
        rc_cl = lint_prose.main([
            '--profile=cl-desc',
            '--syntax=commit',
            '--no-required-footers',
            '--no-vale',
            '--no-harper',
            f'--overlay={overlay_dir}',
            '--format=json',
            '-',
        ])
      self.assertEqual(rc_cl, 0)
      self.assertTrue(json.loads(out_cl.getvalue())['ok'])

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
          err = io.StringIO()
          with mock.patch.object(sys, 'stderr', err):
            self.assertEqual(lint_prose.main(argv), 2)
          self.assertTrue(err.getvalue().strip())

  def test_vale_batch_selects_ext_and_passes_blanked_org_input(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = os.path.join(tmp_dir, 'vale')
      with open(fake_vale, 'w', encoding='utf-8') as file_obj:
        file_obj.write('#!/bin/sh\nexit 0\n')
      os.chmod(fake_vale, 0o755)

      seen: list[tuple[list[str], str]] = []

      def fake_run(cmd, **kwargs):
        seen.append((list(cmd), str(kwargs.get('input', ''))))
        return subprocess.CompletedProcess(
            args=cmd, returncode=0, stdout='{}', stderr=''
        )

      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=fake_run
      ):
        lint_prose.lint_text(
            '#+begin_comment\nHidden.\n#+end_comment\nVisible.\n',
            filename='note.org',
            use_vale=True,
            use_harper=False,
            vale_bin=fake_vale,
        )
        lint_prose.lint_text(
            'Subject: Hidden\n--text follows this line--\nBody.\n',
            filename='*unsent mail*',
            syntax='email',
            use_vale=True,
            use_harper=False,
            vale_bin=fake_vale,
        )
      self.assertEqual(len(seen), 2)
      self.assertIn('--ext=.org', seen[0][0])
      self.assertEqual(seen[0][1], '\n\n\nVisible.')
      self.assertIn('--ext=.md', seen[1][0])
      self.assertEqual(seen[1][1], '\n\nBody.')


class ValeAndEngineTest(unittest.TestCase):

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

  def test_resolve_vale_binary_env_and_fallback_names(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      home_dir = os.path.join(tmp_dir, 'home')
      local_bin = os.path.join(home_dir, '.local', 'bin')
      path_dir = os.path.join(tmp_dir, 'path_bin')
      os.makedirs(local_bin)
      os.makedirs(path_dir)

      explicit_bin = _make_exec(os.path.join(tmp_dir, 'explicit-vale'))
      env_bin = _make_exec(os.path.join(home_dir, 'env-vale'))
      fallback_path_bin = _make_exec(os.path.join(path_dir, 'alt-vale'))
      fallback_local_bin = _make_exec(os.path.join(local_bin, 'local-vale'))
      non_exec = os.path.join(tmp_dir, 'not-exec')
      with open(non_exec, 'w', encoding='utf-8') as file_obj:
        file_obj.write('not executable\n')

      base_env = {'HOME': home_dir, 'PATH': path_dir}
      with mock.patch.dict(os.environ, base_env, clear=True):
        # 1. Explicit arg takes highest precedence and never falls back.
        self.assertEqual(
            vale.resolve_vale_binary(
                explicit_bin, fallback_names=('alt-vale',)
            ),
            explicit_bin,
        )
        self.assertIsNone(
            vale.resolve_vale_binary(non_exec, fallback_names=('alt-vale',))
        )

        # 2. LINT_PROSE_VALE_BIN expands ~ and never silently falls back.
        os.environ['LINT_PROSE_VALE_BIN'] = ' ~/env-vale '
        self.assertEqual(
            vale.resolve_vale_binary(fallback_names=('alt-vale',)),
            env_bin,
        )
        os.environ['LINT_PROSE_VALE_BIN'] = non_exec
        self.assertIsNone(
            vale.resolve_vale_binary(fallback_names=('alt-vale',))
        )

        # 3. Blank env var falls through to PATH and ~/.local/bin fallbacks.
        os.environ['LINT_PROSE_VALE_BIN'] = '   '
        self.assertEqual(
            vale.resolve_vale_binary(fallback_names=('alt-vale', 'local-vale')),
            fallback_path_bin,
        )
        self.assertEqual(
            vale.resolve_vale_binary(fallback_names=('missing', 'local-vale')),
            fallback_local_bin,
        )

        # 4. Per-name lookup: ~/.local/bin/vale beats fallback on PATH, and
        #    PATH/vale beats ~/.local/bin/vale.
        local_vale = _make_exec(os.path.join(local_bin, 'vale'))
        self.assertEqual(
            vale.resolve_vale_binary(fallback_names=('alt-vale',)),
            local_vale,
        )
        standard_vale = _make_exec(os.path.join(path_dir, 'vale'))
        self.assertEqual(
            vale.resolve_vale_binary(fallback_names=('alt-vale',)),
            standard_vale,
        )

        # 5. End-to-end engine threads overlay `vale_bin_names`.
        os.remove(standard_vale)
        os.remove(local_vale)
        overlay_dir = os.path.join(tmp_dir, 'overlay')
        os.makedirs(overlay_dir)
        with open(
            os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
        ) as overlay_file:
          json.dump({'vale_bin_names': ['alt-vale']}, overlay_file)
        invoked_bins: list[str] = []

        def _fake_run(cmd, **_kwargs):
          invoked_bins.append(cmd[0])
          return subprocess.CompletedProcess(cmd, 0, stdout='{}', stderr='')

        with mock.patch.object(
            subprocess, 'run', autospec=True, side_effect=_fake_run
        ):
          result = lint_prose.lint_text(
              'Clean sentence.\n',
              overlay_dir=overlay_dir,
              use_vale=True,
              use_harper=False,
              use_user_glossary=False,
          )
        self.assertEqual(result.backends, ('structural', 'vale'))
        self.assertEqual(invoked_bins, [fallback_path_bin])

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
    if parsed is None:
      self.fail('Expected parsed Vale findings')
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
    spans = mask_blocks.locate_cl_trailers_and_footers(
        doc.source_lines, ('TRAILER:',)
    )
    prepared = engine.prepare_vale_input(doc, cl_footer_spans=spans)
    lines = prepared.split('\n')
    self.assertEqual(len(lines), 14)
    self.assertEqual(lines[0], 'Title')
    self.assertEqual(lines[2], 'Body sentence.')
    self.assertEqual(lines[8], '')
    self.assertEqual(lines[12], '')
    self.assertEqual(lines[13], '')
    self.assertEqual(engine.prepare_vale_input(doc), cl_text)

  def test_lint_files_stages_one_vale_workspace_across_batch(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = os.path.join(tmp_dir, 'vale')
      with open(fake_vale, 'w', encoding='utf-8') as file_obj:
        file_obj.write('#!/bin/sh\nexit 0\n')
      os.chmod(fake_vale, 0o755)
      file_a = os.path.join(tmp_dir, 'a.md')
      file_b = os.path.join(tmp_dir, 'b.md')
      with open(file_a, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean A.\n')
      with open(file_b, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Clean B.\n')

      seen_cmds: list[list[str]] = []
      seen_envs: list[dict[str, str]] = []

      def fake_run(cmd, **kwargs):
        seen_cmds.append(list(cmd))
        seen_envs.append(dict(kwargs.get('env') or {}))
        return subprocess.CompletedProcess(
            args=cmd, returncode=0, stdout='{}', stderr=''
        )

      with (
          mock.patch.dict(
              os.environ,
              {
                  'VALE_CONFIG_PATH': '/hostile/.vale.ini',
                  'VALE_STYLES_PATH': '/hostile/styles',
              },
          ),
          mock.patch.object(
              subprocess, 'run', autospec=True, side_effect=fake_run
          ),
      ):
        result = lint_prose.lint_files(
            [file_a, file_b],
            use_vale=True,
            use_harper=False,
            vale_bin=fake_vale,
        )

      self.assertEqual(result.backends, ('structural', 'vale'))
      self.assertEqual(len(seen_cmds), 2)
      seen_configs = [
          next(arg for arg in cmd if arg.startswith('--config='))
          for cmd in seen_cmds
      ]
      self.assertEqual(seen_configs[0], seen_configs[1])
      for cmd, env in zip(seen_cmds, seen_envs, strict=True):
        self.assertIn('--no-global', cmd)
        self.assertIn('--no-exit', cmd)
        self.assertIn('--ext=.md', cmd)
        self.assertIn('--output=JSON', cmd)
        self.assertNotIn('VALE_CONFIG_PATH', env)
        self.assertNotIn('VALE_STYLES_PATH', env)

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
            overlay_dir=overlay,
            config=compiled,
        )
      with self.assertRaisesRegex(ValueError, 'Cannot specify both config'):
        lint_prose.lint_files(
            ['-'],
            use_vale=False,
            use_harper=False,
            overlay_dir=overlay,
            config=compiled,
        )

      fake_vale = os.path.join(tmp_dir, 'vale')
      with open(fake_vale, 'w', encoding='utf-8') as file_obj:
        file_obj.write('#!/bin/sh\nexit 0\n')
      os.chmod(fake_vale, 0o755)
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
            vale_bin=fake_vale,
            config=compiled,
        )
      self.assertEqual(result.backends, ('structural', 'vale'))
      self.assertEqual(len(captured_ini), 1)
      self.assertIn('BasedOnStyles = cashpw, work', captured_ini[0])

  def test_vale_timeout_and_error_outcomes_preserve_diagnostics(self):
    session = vale.ValeSession(
        vale_bin='/fake/vale', ini_path='/fake/.vale.ini', env={}
    )
    with mock.patch.object(
        subprocess,
        'run',
        autospec=True,
        side_effect=subprocess.TimeoutExpired(cmd=['/fake/vale'], timeout=1.0),
    ):
      timeout_outcome = vale.run_vale_with_session(
          session, text='Hi.\n', filename='a.md', extension='.md', timeout_s=1.0
      )
    self.assertEqual(timeout_outcome.skip_reason, 'timeout')
    self.assertIn('timed out', timeout_outcome.detail)

    with mock.patch.object(
        subprocess,
        'run',
        autospec=True,
        return_value=subprocess.CompletedProcess(
            args=['/fake/vale'], returncode=2, stdout='', stderr='bad config'
        ),
    ):
      err_outcome = vale.run_vale_with_session(
          session, text='Hi.\n', filename='a.md', extension='.md'
      )
    self.assertEqual(err_outcome.skip_reason, 'execution_error')
    self.assertEqual(err_outcome.detail, 'bad config')

    with mock.patch.object(
        subprocess,
        'run',
        autospec=True,
        side_effect=OSError('exec format error'),
    ):
      oserr_outcome = vale.run_vale_with_session(
          session, text='Hi.\n', filename='a.md', extension='.md'
      )
    self.assertEqual(oserr_outcome.skip_reason, 'execution_error')
    self.assertIn('exec format error', oserr_outcome.detail)

    with mock.patch.object(
        subprocess,
        'run',
        autospec=True,
        return_value=subprocess.CompletedProcess(
            args=['/fake/vale'], returncode=0, stdout='{broken', stderr=''
        ),
    ):
      json_outcome = vale.run_vale_with_session(
          session, text='Hi.\n', filename='a.md', extension='.md'
      )
    self.assertEqual(json_outcome.skip_reason, 'invalid_json')
    self.assertIn('invalid JSON', json_outcome.detail)

  def test_vale_batch_preserves_details_and_breaks_on_execution_error(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = os.path.join(tmp_dir, 'vale')
      with open(fake_vale, 'w', encoding='utf-8') as file_obj:
        file_obj.write('#!/bin/sh\nexit 0\n')
      os.chmod(fake_vale, 0o755)
      paths = [os.path.join(tmp_dir, name) for name in ('a.md', 'b.md', 'c.md')]
      for path in paths:
        with open(path, 'w', encoding='utf-8') as file_obj:
          file_obj.write('Clean prose.\n')

      partial_calls = 0

      def partial_run(cmd, **_kwargs):
        nonlocal partial_calls
        partial_calls += 1
        if partial_calls == 1:
          raise subprocess.TimeoutExpired(cmd=cmd, timeout=1.0)
        if partial_calls == 2:
          return subprocess.CompletedProcess(
              args=cmd, returncode=0, stdout='{not json', stderr=''
          )
        return subprocess.CompletedProcess(
            args=cmd, returncode=0, stdout='{}', stderr=''
        )

      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=partial_run
      ):
        partial_res = lint_prose.lint_files(
            paths, use_vale=True, use_harper=False, vale_bin=fake_vale
        )
      self.assertEqual(partial_calls, 3)
      self.assertEqual(partial_res.backends, ('structural', 'vale'))
      vale_skip = partial_res.skipped_backends['vale']
      self.assertIn(f'timeout: {paths[0]}:', vale_skip)
      self.assertIn('timed out', vale_skip)
      self.assertIn(f'invalid_json: {paths[1]}:', vale_skip)

      exec_err_calls = 0

      def exec_err_run(cmd, **_kwargs):
        nonlocal exec_err_calls
        exec_err_calls += 1
        return subprocess.CompletedProcess(
            args=cmd, returncode=2, stdout='', stderr='invalid style'
        )

      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=exec_err_run
      ):
        err_res = lint_prose.lint_files(
            paths, use_vale=True, use_harper=False, vale_bin=fake_vale
        )
      self.assertEqual(exec_err_calls, 1)
      self.assertEqual(err_res.backends, ('structural',))
      self.assertEqual(
          err_res.skipped_backends['vale'],
          f'execution_error: {paths[0]}: invalid style',
      )

  def test_missing_vale_binary_and_styles_degrade_gracefully(self):
    res_missing_bin = lint_prose.lint_text(
        'Clean sentence.\n',
        use_vale=True,
        use_harper=False,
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
      fake_vale = os.path.join(tmp_dir, 'vale')
      with open(fake_vale, 'w', encoding='utf-8') as file_obj:
        file_obj.write('#!/bin/sh\nexit 0\n')
      os.chmod(fake_vale, 0o755)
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

  def test_strict_mode_flips_warning_only_ok_and_cli_exit_code(self):
    warning_doc = 'Status returned `HTTP 403` on retry.\n'
    non_strict = lint_prose.lint_text(
        warning_doc, strict=False, use_vale=False, use_harper=False
    )
    strict_res = lint_prose.lint_text(
        warning_doc, strict=True, use_vale=False, use_harper=False
    )
    self.assertTrue(non_strict.ok)
    self.assertFalse(strict_res.ok)
    self.assertEqual(
        [finding.severity for finding in strict_res.findings], ['warning']
    )

    with tempfile.TemporaryDirectory() as tmp_dir:
      sample = os.path.join(tmp_dir, 'warn.md')
      with open(sample, 'w', encoding='utf-8') as file_obj:
        file_obj.write(warning_doc)
      out_default, out_strict = io.StringIO(), io.StringIO()
      with mock.patch.object(sys, 'stdout', out_default):
        rc_default = lint_prose.main(
            ['--no-vale', '--no-harper', '--format=json', sample]
        )
      with mock.patch.object(sys, 'stdout', out_strict):
        rc_strict = lint_prose.main(
            ['--no-vale', '--no-harper', '--strict', '--format=json', sample]
        )
      self.assertEqual(rc_default, 0)
      self.assertTrue(json.loads(out_default.getvalue())['ok'])
      self.assertEqual(rc_strict, 1)
      self.assertFalse(json.loads(out_strict.getvalue())['ok'])

  def test_cli_main_exit_code_2_and_missing_vale_json_stderr_separation(self):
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
          err = io.StringIO()
          with mock.patch.object(sys, 'stderr', err):
            self.assertEqual(lint_prose.main(argv), 2)
          self.assertTrue(err.getvalue().strip())

      out = io.StringIO()
      err = io.StringIO()
      with (
          mock.patch.object(
              vale, 'resolve_vale_binary', autospec=True, return_value=None
          ),
          mock.patch.object(sys, 'stdout', out),
          mock.patch.object(sys, 'stderr', err),
      ):
        rc = lint_prose.main(['--no-harper', '--format=json', sample])
      self.assertEqual(rc, 0)
      payload = json.loads(out.getvalue())
      self.assertEqual(
          payload['skipped_backends'], {'vale': 'binary_not_found'}
      )
      self.assertIn('skipped vale (binary_not_found)', err.getvalue())

      out_override = io.StringIO()
      err_override = io.StringIO()
      bad_override = os.path.join(tmp_dir, 'missing-vale')
      with (
          mock.patch.dict(
              os.environ, {'LINT_PROSE_VALE_BIN': bad_override}, clear=False
          ),
          mock.patch.object(sys, 'stdout', out_override),
          mock.patch.object(sys, 'stderr', err_override),
      ):
        rc_override = lint_prose.main(['--no-harper', '--format=json', sample])
      self.assertEqual(rc_override, 0)
      override_payload = json.loads(out_override.getvalue())
      self.assertEqual(
          override_payload['skipped_backends'], {'vale': 'binary_not_found'}
      )
      self.assertIn(
          f'skipped vale (binary_not_found; LINT_PROSE_VALE_BIN={bad_override}'
          ' is not an executable file)',
          err_override.getvalue(),
      )

      out_bare = io.StringIO()
      err_bare = io.StringIO()
      with (
          mock.patch.dict(
              os.environ, {'LINT_PROSE_VALE_BIN': 'vale'}, clear=False
          ),
          mock.patch.object(sys, 'stdout', out_bare),
          mock.patch.object(sys, 'stderr', err_bare),
      ):
        rc_bare = lint_prose.main(['--no-harper', '--format=json', sample])
      self.assertEqual(rc_bare, 0)
      self.assertEqual(
          json.loads(out_bare.getvalue())['skipped_backends'],
          {'vale': 'binary_not_found'},
      )
      self.assertIn(
          'skipped vale (binary_not_found; LINT_PROSE_VALE_BIN=vale is not an'
          ' executable file)',
          err_bare.getvalue(),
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
          [file_b, file_a], use_vale=False, use_harper=False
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

    clean_res = lint_prose.lint_text(
        'Clean.\n', use_vale=False, use_harper=False
    )
    self.assertEqual(lint_prose.format_result_text(clean_res), '')

  def test_rules_patterns_direct_exports(self):
    doc = lint_prose.mask_markdown('Clean prose.\n')
    self.assertEqual(
        rules_patterns.build_scoped_text(doc, models.PatternScope.PROSE),
        'Clean prose.',
    )
    self.assertEqual(
        rules_cl.check_cl_subject(doc, 72),
        (
            models.Finding(
                file='<stdin>',
                line=1,
                col=12,
                rule='cl-hygiene',
                severity='error',
                backend='structural',
                match='.',
                message='Subject line must not end with a trailing period.',
                fix='Drop the trailing period on line 1.',
            ),
        ),
    )


class CliErgonomicsAndStyleAsInfoTest(unittest.TestCase):

  def _personal_lint(self, text: str, **kwargs):
    with tempfile.TemporaryDirectory() as empty_dir:
      return lint_prose.lint_text(
          text,
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
          **kwargs,
      )

  def test_disable_suppresses_overridable_but_not_safety(self):
    text = (
        'Line — dash and `HTTP 403` plus missing [^1] and oaicite:123 leak.\n'
    )
    result = self._personal_lint(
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
    )

  def test_disable_invalid_empty_raises_value_error(self):
    for bad in (('',), (' , ',)):
      with self.subTest(bad=bad):
        with self.assertRaisesRegex(ValueError, '--disable'):
          config.parse_disabled_rules(bad)

  def test_baseline_gates_overridable_and_never_masks_safety(self):
    two_dashes = 'First — dash.\nSecond — dash.\n'
    self.assertFalse(self._personal_lint(two_dashes, baseline=1).ok)
    self.assertTrue(self._personal_lint(two_dashes, baseline=2).ok)

    strict_text = 'First — dash.\nStatus `HTTP 403`.\n'
    self.assertTrue(self._personal_lint(strict_text, baseline=1).ok)
    self.assertFalse(
        self._personal_lint(strict_text, strict=True, baseline=1).ok
    )
    self.assertTrue(
        self._personal_lint(strict_text, strict=True, baseline=2).ok
    )

    # Broken-rendering syntax errors are overridable under --baseline.
    syntax_text = 'Missing footnote [^1].\n'
    self.assertFalse(self._personal_lint(syntax_text, baseline=0).ok)
    self.assertTrue(self._personal_lint(syntax_text, baseline=1).ok)

    leak_text = 'Clean line with oaicite:999 leak.\n'
    self.assertFalse(self._personal_lint(leak_text, baseline=10).ok)

    with self.assertRaisesRegex(ValueError, '--baseline'):
      self._personal_lint('Clean.\n', baseline=-1)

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
    result = self._personal_lint(md_doc, style_as_info=True, strict=True)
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
    soft_result = self._personal_lint(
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
    soft_bug = self._personal_lint(
        bug_style_only, profile='bug', style_as_info=True
    )
    self.assertTrue(soft_bug.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft_bug.findings],
        [('details-layer', 'info')],
    )

    bug_broken_tags = '<details><summary>Bad</summary>\nBody\n</details>\n'
    broken_bug = self._personal_lint(
        bug_broken_tags, profile='bug', style_as_info=True
    )
    self.assertFalse(broken_bug.ok)
    self.assertTrue(broken_bug.findings)
    self.assertTrue(
        all(finding.severity == 'error' for finding in broken_bug.findings)
    )

    cl_style_only = 'Add parser support.\n\nWhat?\n\nDetails.\n'
    soft_cl = self._personal_lint(
        cl_style_only, profile='cl-desc', style_as_info=True
    )
    self.assertTrue(soft_cl.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft_cl.findings],
        [('cl-hygiene', 'info'), ('cl-hygiene', 'info')],
    )

    cl_missing_md_tag = 'Add `code` support\n\nBody with `token`.\n'
    broken_cl = self._personal_lint(
        cl_missing_md_tag, profile='cl-desc', style_as_info=True
    )
    self.assertFalse(broken_cl.ok)
    sevs = {finding.message: finding.severity for finding in broken_cl.findings}
    self.assertEqual(
        sevs['Subject line must be plain text without backticks.'], 'info'
    )
    self.assertEqual(
        sevs[
            'Markdown formatting requires "MARKDOWN=true" in the footer block.'
        ],
        'error',
    )

  def test_glossary_loading_inline_file_and_user_default(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      proj_file = os.path.join(tmp_dir, 'project.txt')
      with open(proj_file, 'w', encoding='utf-8') as file_obj:
        file_obj.write('# Project glossary\n\nLAP\n  MTR  \nLAP\n')
      user_file = os.path.join(tmp_dir, 'user.txt')
      with open(user_file, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Pathfinder\nLAP\n')

      terms = config.load_glossary_terms(
          (proj_file, 'CustomFoo, MTR, BarBaz'),
          use_user_glossary=True,
          user_glossary_path=user_file,
      )
      self.assertEqual(
          terms, ('Pathfinder', 'LAP', 'MTR', 'CustomFoo', 'BarBaz')
      )

      with self.assertRaisesRegex(FileNotFoundError, 'Glossary file not found'):
        config.load_glossary_terms(
            (os.path.join(tmp_dir, 'missing.txt'),),
            use_user_glossary=False,
        )
      with self.assertRaisesRegex(FileNotFoundError, 'Glossary file not found'):
        config.load_glossary_terms(
            (os.path.join(tmp_dir, 'missing.glossary'),),
            use_user_glossary=False,
        )
      with self.assertRaisesRegex(FileNotFoundError, 'Glossary file not found'):
        config.load_glossary_terms(
            (os.path.join(tmp_dir, 'sub', 'terms'),),
            use_user_glossary=False,
        )
      with self.assertRaisesRegex(ValueError, 'Glossary path is a directory'):
        config.load_glossary_terms((tmp_dir,), use_user_glossary=False)
      # Bare inline terms matching a CWD directory name stay inline terms,
      # while explicit path-shaped directories still raise ValueError.
      os.makedirs(os.path.join(tmp_dir, 'maps'))
      orig_cwd = os.getcwd()
      os.chdir(tmp_dir)
      try:
        self.assertEqual(
            config.load_glossary_terms(('maps',), use_user_glossary=False),
            ('maps',),
        )
        with self.assertRaisesRegex(ValueError, 'Glossary path is a directory'):
          config.load_glossary_terms(('./maps',), use_user_glossary=False)
      finally:
        os.chdir(orig_cwd)
      with self.assertRaisesRegex(ValueError, '--glossary'):
        config.load_glossary_terms(('',), use_user_glossary=False)
      with self.assertRaisesRegex(ValueError, '--glossary'):
        config.load_glossary_terms((' , ',), use_user_glossary=False)

      # Env var and default ~/.config/lint_prose/glossary.txt discovery paths.
      with mock.patch.dict(
          os.environ, {'LINT_PROSE_GLOSSARY_PATH': user_file}, clear=False
      ):
        self.assertEqual(
            config.resolve_user_glossary_path(None), os.path.realpath(user_file)
        )
        self.assertEqual(
            config.load_glossary_terms(
                (), use_user_glossary=False, user_glossary_path=user_file
            ),
            (),
        )
      with mock.patch.dict(
          os.environ,
          {'LINT_PROSE_GLOSSARY_PATH': os.path.join(tmp_dir, 'missing.txt')},
          clear=False,
      ):
        with self.assertRaisesRegex(
            FileNotFoundError, 'Glossary file not found'
        ):
          config.resolve_user_glossary_path(None)
        # Profiles without acronyms and safety-only paths skip host glossary.
        no_vale_res = lint_prose.lint_text(
            'Update config\n\nBody.\n',
            profile='cl-desc',
            overlay_dir=tmp_dir,
            use_vale=False,
            use_harper=False,
        )
        self.assertTrue(no_vale_res.ok)
        safety_res = lint_prose.lint_text(
            'Clean line.\n',
            overlay_dir=tmp_dir,
            safety_only=True,
            use_vale=True,
        )
        self.assertTrue(safety_res.ok)

      with mock.patch.dict(
          os.environ, {'LINT_PROSE_GLOSSARY_PATH': tmp_dir}, clear=False
      ):
        with self.assertRaisesRegex(ValueError, 'Glossary path is a directory'):
          config.resolve_user_glossary_path(None)

      fake_home = os.path.join(tmp_dir, 'home')
      default_dir = os.path.join(fake_home, '.config', 'lint_prose')
      os.makedirs(default_dir)
      default_file = os.path.join(default_dir, 'glossary.txt')
      with mock.patch.dict(
          os.environ,
          {'HOME': fake_home, 'LINT_PROSE_GLOSSARY_PATH': ''},
          clear=False,
      ):
        self.assertIsNone(config.resolve_user_glossary_path(None))
        # A directory at the default path is silently ignored.
        os.makedirs(default_file)
        self.assertIsNone(config.resolve_user_glossary_path(None))
        os.rmdir(default_file)
        with open(default_file, 'w', encoding='utf-8') as file_obj:
          file_obj.write('DefaultTerm\n')
        self.assertEqual(
            config.resolve_user_glossary_path(None),
            os.path.realpath(default_file),
        )

  def test_vale_staging_writes_escaped_glossary_vocab_and_avoids_collisions(
      self,
  ):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_vale = os.path.join(tmp_dir, 'vale')
      with open(fake_vale, 'w', encoding='utf-8') as file_obj:
        file_obj.write('#!/bin/sh\nexit 0\n')
      os.chmod(fake_vale, 0o755)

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
      fake_vale = os.path.join(tmp_dir, 'vale')
      with open(fake_vale, 'w', encoding='utf-8') as file_obj:
        file_obj.write('#!/bin/sh\nexit 0\n')
      os.chmod(fake_vale, 0o755)

      captured_ini: list[str] = []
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

      def _fake_run(cmd, **kwargs):
        del kwargs
        ini_flag = next(arg for arg in cmd if arg.startswith('--config='))
        with open(ini_flag.split('=', 1)[1], encoding='utf-8') as ini_obj:
          captured_ini.append(ini_obj.read())
        return subprocess.CompletedProcess(
            cmd, 0, stdout=fake_alerts, stderr=''
        )

      with mock.patch.object(
          subprocess, 'run', side_effect=_fake_run, autospec=True
      ):
        res_disabled = lint_prose.lint_text(
            'Leverage various tools\n',
            profile='cl-desc',
            require_footers=False,
            overlay_dir=tmp_dir,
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
      self.assertEqual(len(captured_ini), 1)
      ini_text = captured_ini[0]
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

  def test_stats_flag_text_and_json_output(self):
    doc = (
        'Short one. '
        'A slightly longer sentence with `token` inside it here.\n\n'
        'Line — dash.\n'
    )
    result = self._personal_lint(doc, include_stats=True)
    stats = result.stats
    self.assertIsNotNone(stats)
    self.assertEqual(stats.files, 1)
    self.assertEqual(stats.words, 12)
    self.assertEqual(stats.code_spans, 1)
    self.assertEqual(stats.backticks_per_100w, 8.33)
    self.assertEqual(stats.sentences, 3)
    self.assertEqual(stats.sentence_words_p50, 2)
    self.assertEqual(stats.sentence_words_p90, 9)
    self.assertEqual(stats.errors, 1)
    self.assertEqual(stats.warnings, 0)
    self.assertEqual(stats.info, 0)

    rendered = lint_prose.format_result_text(result)
    self.assertTrue(
        rendered.endswith(
            'stats: 12 words, 8.33 backticks/100w, sentence P50/P90 2/9w, '
            '1 errors, 0 warnings, 0 info'
        )
    )

    payload = json.loads(lint_prose.format_result_json(result))
    self.assertNotIn('syntax_error', payload['findings'][0])
    self.assertEqual(
        payload['stats'],
        {
            'files': 1,
            'words': 12,
            'code_spans': 1,
            'backticks_per_100w': 8.33,
            'sentences': 3,
            'sentence_words_p50': 2,
            'sentence_words_p90': 9,
            'errors': 1,
            'warnings': 0,
            'info': 0,
        },
    )

    clean_stats = self._personal_lint('Clean prose.\n', include_stats=True)
    self.assertTrue(
        lint_prose.format_result_text(clean_stats).startswith('stats: ')
    )
    clean_no_stats = self._personal_lint('Clean prose.\n', include_stats=False)
    self.assertNotIn(
        'stats', json.loads(lint_prose.format_result_json(clean_no_stats))
    )

  def test_stats_edge_cases_and_final_finding_counts(self):
    # Empty and code-fence-only docs produce zero words and 0.0 rate.
    empty_res = self._personal_lint('', include_stats=True)
    empty_stats = empty_res.stats
    self.assertIsNotNone(empty_stats)
    self.assertEqual(empty_stats.words, 0)
    self.assertEqual(empty_stats.backticks_per_100w, 0.0)
    self.assertEqual(empty_stats.sentences, 0)
    self.assertEqual(empty_stats.sentence_words_p50, 0)
    self.assertEqual(empty_stats.sentence_words_p90, 0)

    fence_only = self._personal_lint(
        '```python\nx = 1\n```\n', include_stats=True
    )
    fence_stats = fence_only.stats
    self.assertIsNotNone(fence_stats)
    self.assertEqual(fence_stats.words, 0)
    self.assertEqual(fence_stats.backticks_per_100w, 0.0)

    # Multi-line wrapped paragraph with inline code span on continuation line.
    wrapped = 'First sentence here.\nSecond line has `code_span` inside it.\n'
    wrapped_res = self._personal_lint(wrapped, include_stats=True)
    wrapped_stats = wrapped_res.stats
    self.assertIsNotNone(wrapped_stats)
    self.assertEqual(wrapped_stats.sentences, 2)
    self.assertEqual(wrapped_stats.sentence_words_p50, 3)
    self.assertEqual(wrapped_stats.sentence_words_p90, 6)

    # Multi-file aggregation computes percentiles over combined sentences.
    with tempfile.TemporaryDirectory() as tmp_dir:
      path_a = os.path.join(tmp_dir, 'a.md')
      path_b = os.path.join(tmp_dir, 'b.md')
      with open(path_a, 'w', encoding='utf-8') as file_obj:
        file_obj.write('One. Two.\n')
      with open(path_b, 'w', encoding='utf-8') as file_obj:
        file_obj.write('One two three four five six seven eight nine ten.\n')
      multi_res = lint_prose.lint_files(
          [path_a, path_b],
          overlay_dir=tmp_dir,
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
          include_stats=True,
      )
      multi_stats = multi_res.stats
      self.assertIsNotNone(multi_stats)
      self.assertEqual(multi_stats.files, 2)
      self.assertEqual(multi_stats.sentences, 3)
      self.assertEqual(multi_stats.sentence_words_p50, 1)
      self.assertEqual(multi_stats.sentence_words_p90, 10)

    # Stats reflect post-filter/post-style-as-info findings.
    mixed = 'Line — dash and `HTTP 403` status.\n'
    disabled_res = self._personal_lint(
        mixed, disabled_rules=('em-dash',), include_stats=True
    )
    disabled_stats = disabled_res.stats
    self.assertIsNotNone(disabled_stats)
    self.assertEqual(disabled_stats.errors, 0)
    self.assertEqual(disabled_stats.warnings, 1)
    self.assertEqual(disabled_stats.info, 0)

    soft_res = self._personal_lint(
        mixed, style_as_info=True, include_stats=True
    )
    soft_stats = soft_res.stats
    self.assertIsNotNone(soft_stats)
    self.assertEqual(soft_stats.errors, 0)
    self.assertEqual(soft_stats.warnings, 0)
    self.assertEqual(soft_stats.info, 2)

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
          out_buf = io.StringIO()
          err_buf = io.StringIO()
          with mock.patch.object(sys, 'stdout', out_buf):
            with mock.patch.object(sys, 'stderr', err_buf):
              rc = lint_prose.main([*extra_args, *base_args])
          self.assertEqual(rc, want_rc, msg=f'stderr={err_buf.getvalue()!r}')


class AcronymsRulesTest(unittest.TestCase):

  def _personal_lint(self, text: str, **kwargs):
    with tempfile.TemporaryDirectory() as empty_dir:
      return lint_prose.lint_text(
          text,
          overlay_dir=empty_dir,
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
          **kwargs,
      )

  def test_single_use_and_long_acronyms_flagged_without_upper_cap(self):
    doc = 'We compute LAP and OPENAPI on every route.\n'
    result = self._personal_lint(doc)
    matches = [
        finding.match
        for finding in result.findings
        if finding.rule == 'unexpanded-acronym'
    ]
    self.assertEqual(matches, ['LAP', 'OPENAPI'])
    self.assertEqual(
        [finding.severity for finding in result.findings],
        ['warning', 'warning'],
    )
    self.assertTrue(result.ok)

  def test_forward_definition_order_and_late_definition(self):
    defined = (
        'We compute Lane Aware Polyline (LAP) once. '
        'The Missed Turn Rate (MTR) stays low. '
        'Later steps reuse LAP, LAPs, and MTR cleanly.\n'
    )
    self.assertEqual(self._personal_lint(defined).findings, ())

    wrapped_forward = (
        'Compute Lane Aware\nPolyline (LAP) and Missed Turn Rate\n(MTR). '
        'Reuse LAP and MTR later.\n'
    )
    self.assertEqual(self._personal_lint(wrapped_forward).findings, ())

    late = (
        'Line one uses LAP early.\n\n'
        'Line three defines Lane Aware Polyline (LAP).\n'
    )
    result = self._personal_lint(late)
    self.assertEqual(len(result.findings), 1)
    finding = result.findings[0]
    self.assertEqual(finding.rule, 'unexpanded-acronym')
    self.assertEqual(finding.line, 1)
    self.assertEqual(finding.match, 'LAP')
    self.assertIn('before its first expansion on line 3', finding.message)

    # Non-expansion parentheticals and spaceless calls do not define acronyms.
    for snippet, want_match in (
        ('Use the Foo (BAR) here and BAR later.\n', 'BAR'),
        ('Check the new route (LAP) and reuse LAP.\n', 'LAP'),
        ('See foo(LAP) before LAP.\n', 'LAP'),
        ('Line one words\n\n(LAP) later.\n', 'LAP'),
    ):
      with self.subTest(snippet=snippet):
        res = self._personal_lint(snippet)
        self.assertEqual([f.match for f in res.findings], [want_match])

  def test_reverse_definition_flagged_with_rewrite_guidance(self):
    doc = (
        'We compute LAP (Lane Aware Polyline) on every route. '
        'Downstream steps reuse LAP without repeating the name.\n'
    )
    result = self._personal_lint(doc)
    self.assertEqual(len(result.findings), 1)
    finding = result.findings[0]
    self.assertEqual(finding.rule, 'unexpanded-acronym')
    self.assertEqual(finding.match, 'LAP (Lane Aware Polyline)')
    self.assertIn(
        'please rewrite to "Lane Aware Polyline (LAP)"', finding.message
    )
    self.assertEqual(
        finding.fix, 'Please rewrite to "Lane Aware Polyline (LAP)".'
    )

    # Compound, internal-letter, X-prefix, and plural reverse definitions.
    for snippet, want_rewrite in (
        ('XSS (Cross-Site Scripting)', 'Cross-Site Scripting (XSS)'),
        ('JSF (JavaScript Framework)', 'JavaScript Framework (JSF)'),
        (
            'HTTP (HyperText Transfer Protocol)',
            'HyperText Transfer Protocol (HTTP)',
        ),
        ('DBBS (DataBase Backup Service)', 'DataBase Backup Service (DBBS)'),
        ('LAPs (Lane Aware Polylines)', 'Lane Aware Polylines (LAPs)'),
        ('LAP (Lane Aware\nPolyline)', 'Lane Aware Polyline (LAP)'),
        (
            'API (Application Programming\nInterface)',
            'Application Programming Interface (API)',
        ),
    ):
      with self.subTest(snippet=snippet):
        res = self._personal_lint(f'Check {snippet} cleanly.\n')
        self.assertEqual(len(res.findings), 1)
        self.assertIn(
            f'please rewrite to "{want_rewrite}"', res.findings[0].message
        )

    # Blank line breaks a reverse parenthetical so it does not cross blocks.
    split_reverse = 'Check LAP (Lane Aware\n\nPolyline) later.\n'
    split_res = self._personal_lint(split_reverse)
    self.assertEqual([finding.match for finding in split_res.findings], ['LAP'])
    self.assertNotIn('reverse order', split_res.findings[0].message)

    # Direct check_unexpanded_acronyms returns findings in document order.
    order_doc = lint_prose.mask_markdown(
        'Line one uses ZZZ bare.\n\nLine three has LAP (Lane Aware Polyline).\n'
    )
    direct = rules_acronyms.check_unexpanded_acronyms(
        order_doc,
        models.AcronymsConfig(enabled=True, min_count=1),
        known_acronyms=frozenset(),
    )
    self.assertEqual(
        [(finding.line, finding.match) for finding in direct],
        [(1, 'ZZZ'), (3, 'LAP (Lane Aware Polyline)')],
    )

  def test_non_expansion_parentheticals_are_not_reverse_definitions(self):
    known_doc = (
        'Use API (v2), HTTP (port 80), CPU (measured idle), '
        'SLO (tracks Service Level Objective), and '
        'URL (returns unique resource links) safely.\n'
    )
    self.assertEqual(self._personal_lint(known_doc).findings, ())

    # Includes digit-free lead-word phrases, unanchored verbs, and rejects.
    unknown_doc = (
        'Check LAP (see section 2), MTR (optional), NSD (not seen directly), '
        'UBR (used by routing), ABC (abacus tool), APPL (Application log), '
        'ANLR (Application ready), ABBZ (Ab Zzz), and '
        'QRS (tracks Query Routing Service) now.\n'
    )
    result = self._personal_lint(unknown_doc)
    self.assertEqual(
        [finding.match for finding in result.findings],
        ['LAP', 'MTR', 'NSD', 'UBR', 'ABC', 'APPL', 'ANLR', 'ABBZ', 'QRS'],
    )
    for finding in result.findings:
      self.assertNotIn('reverse order', finding.message)

  def test_known_acronyms_snake_case_code_spans_and_glossary(self):
    doc = (
        'WARNING: API, SLOs, HTTP, MAX_RETRY_COUNT, README.org, CUSTOM.txtpb, '
        'README, and `UNKN` stay quiet.\n'
    )
    self.assertEqual(self._personal_lint(doc).findings, ())

    # Bracketed editorial tags are blanked while prose after `:` stays linted.
    editorial = (
        'Baseline is [NEEDS HUMAN INPUT: measure latency] and '
        '[UNVERIFIED: check via metrics] plus [STRUCTURAL GAP: add cap].\n'
    )
    self.assertEqual(self._personal_lint(editorial).findings, ())
    editorial_with_acr = 'Check [NEEDS HUMAN INPUT: measure LAP latency].\n'
    self.assertEqual(
        [
            (finding.match, finding.col)
            for finding in self._personal_lint(editorial_with_acr).findings
        ],
        [('LAP', editorial_with_acr.index('LAP') + 1)],
    )

    sentence_end = 'We compute LAP. Next sentence stays clean.\n'
    sentence_res = self._personal_lint(sentence_end)
    self.assertEqual(
        [finding.match for finding in sentence_res.findings],
        ['LAP'],
    )

    glossary_doc = 'Compute LAP and MTR metrics cleanly.\n'
    self.assertEqual(
        self._personal_lint(glossary_doc, glossary=('LAP,MTR',)).findings,
        (),
    )

    # Long hyphenated strings without `(ACR)` do not backtrack exponentially.
    hyphenated = 'Check foo' + '--a' * 40 + ' and bar' + '-b' * 40 + '.\n'
    self.assertEqual(self._personal_lint(hyphenated).findings, ())

  def test_overlay_vocab_accept_txt_and_min_count_override(self):
    with tempfile.TemporaryDirectory() as overlay_dir:
      vocab_dir = os.path.join(overlay_dir, 'vale_styles', 'vocab')
      os.makedirs(vocab_dir)
      accept_path = os.path.join(vocab_dir, 'accept.txt')
      with open(accept_path, 'w', encoding='utf-8') as vocab_file:
        vocab_file.write('ACME\nCustomTool\n')
      nested_dir = os.path.join(overlay_dir, 'vale_styles', 'Vocab', 'extra')
      os.makedirs(nested_dir)
      with open(
          os.path.join(nested_dir, 'accept.txt'), 'w', encoding='utf-8'
      ) as nested_file:
        nested_file.write('NESTED\n')
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as ovr_file:
        json.dump(
            {'profiles': {'human-doc': {'acronyms': {'min_count': 3}}}},
            ovr_file,
        )

      doc = (
          'ACME and NESTED work. Two uses of FOO and FOO stay quiet. '
          'BAR BAR BAR.\n'
      )
      result = lint_prose.lint_text(
          doc,
          overlay_dir=overlay_dir,
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
      )
      self.assertEqual([finding.match for finding in result.findings], ['BAR'])
      self.assertIn('used 3 times', result.findings[0].message)

      # Updating accept.txt invalidates the compiled config cache.
      with open(accept_path, 'w', encoding='utf-8') as vocab_file:
        vocab_file.write('ACME\nBAR\n')
      refreshed = lint_prose.lint_text(
          doc,
          overlay_dir=overlay_dir,
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
      )
      self.assertEqual(refreshed.findings, ())

      # Corrupt accept.txt does not fail open safety_only checks.
      with open(accept_path, 'wb') as corrupt_file:
        corrupt_file.write(b'\xff\xfe\x00')
      safety_res = lint_prose.lint_text(
          'Leak oaicite:77.\n',
          overlay_dir=overlay_dir,
          safety_only=True,
          use_vale=False,
          use_harper=False,
          use_user_glossary=False,
      )
      self.assertFalse(safety_res.ok)
      self.assertEqual(
          [finding.rule for finding in safety_res.findings],
          ['ai-citation-leak'],
      )

  def test_bug_skips_details_and_cl_desc_disables_acronyms(self):
    bug_doc = (
        'Plain prose above fold.\n\n'
        '<details>\n\n'
        '<summary>Details</summary>\n\n'
        'Internal LAP and MTR tokens inside fold.\n\n'
        '</details>\n'
    )
    self.assertEqual(self._personal_lint(bug_doc, profile='bug').findings, ())

    # On human-doc, <details> stays checked while For agents is skipped and
    # definitions inside For agents do not satisfy later body uses.
    human_zones = (
        '## For agents\n\n'
        'Internal Lane Aware Polyline (LAP) and ZZZ stay quiet.\n\n'
        '## Body\n\n'
        'Uses LAP bare here.\n\n'
        '<details>\n\n'
        '<summary>Details</summary>\n\n'
        'Uses MTR inside fold.\n\n'
        '</details>\n'
    )
    human_res = self._personal_lint(human_zones, profile='human-doc')
    self.assertEqual(
        [finding.match for finding in human_res.findings], ['LAP', 'MTR']
    )

    bug_above_res = self._personal_lint('Uses LAP above fold.\n', profile='bug')
    self.assertEqual(
        [finding.match for finding in bug_above_res.findings],
        ['LAP'],
    )

    cl_doc = 'Update LAP routing\n\nUses LAP directly.\n'
    self.assertEqual(
        self._personal_lint(cl_doc, profile='cl-desc').findings, ()
    )

    soft = self._personal_lint(
        'Uses LAP once.\n', style_as_info=True, strict=True
    )
    self.assertTrue(soft.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft.findings],
        [('unexpanded-acronym', 'info')],
    )


def assert_corpus_expectations(
    test_case: unittest.TestCase,
    case_id: str,
    findings: Sequence[models.Finding],
    *,
    must_flag: Sequence[Mapping[str, object]],
    must_not_flag: Sequence[str],
    must_not_flag_lines: Sequence[int],
) -> None:
  """Verifies recall and precision assertions from a corpus manifest."""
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
        msg=f'{case_id}: missing expected finding {req!r}; got {findings!r}',
    )

  if '*' in must_not_flag:
    test_case.assertFalse(
        findings,
        msg=f'{case_id}: expected zero findings, got {findings!r}',
    )
  else:
    forbidden = set(must_not_flag)
    for finding in findings:
      test_case.assertNotIn(
          finding.rule,
          forbidden,
          msg=f'{case_id}: unexpected forbidden rule {finding!r}',
      )

  forbidden_lines = set(must_not_flag_lines)
  for finding in findings:
    test_case.assertNotIn(
        finding.line,
        forbidden_lines,
        msg=f'{case_id}: unexpected finding on masked line {finding!r}',
    )


class GoldenRegressionCorpusTest(unittest.TestCase):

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
    prepared = engine.prepare_vale_input(doc, cl_footer_spans=None)
    lines = prepared.splitlines()
    self.assertEqual(len(lines), len(doc.source_lines))
    self.assertEqual(lines[:4], ['', '', '', ''])
    self.assertEqual(lines[4], 'Body prose stays intact.')
    self.assertEqual(lines[5:], ['```text', 'fenced code', '```'])

  def test_generic_golden_corpus_structural_precision_and_recall(self):
    testdata_dir = os.path.join(config.resolve_base_dir(), 'testdata')
    manifest_path = os.path.join(testdata_dir, 'manifest.json')
    with open(manifest_path, encoding='utf-8') as manifest_file:
      manifest = json.load(manifest_file)
    cases = manifest['cases']
    self.assertTrue(cases)

    with tempfile.TemporaryDirectory() as empty_dir:
      for case in cases:
        case_id = case['id']
        with self.subTest(case=case_id):
          fixture_path = os.path.join(testdata_dir, case['file'])
          with open(fixture_path, encoding='utf-8') as fixture_file:
            text = fixture_file.read()
          raw_lines = text.splitlines()
          for field in (
              'structural_must_not_flag_lines',
              'vale_must_not_flag_lines',
          ):
            for line_no in case.get(field, ()):
              self.assertGreaterEqual(line_no, 1, msg=f'{case_id}:{field}')
              self.assertLessEqual(
                  line_no, len(raw_lines), msg=f'{case_id}:{field}'
              )
              self.assertTrue(
                  raw_lines[line_no - 1].strip(),
                  msg=f'{case_id}:{field} points to blank line {line_no}',
              )
          for field in ('structural_must_flag', 'vale_must_flag'):
            for req in case.get(field, ()):
              self.assertTrue(
                  str(req.get('rule', '')).strip(),
                  msg=f'{case_id}:{field} missing rule in {req!r}',
              )
              if (line_no := req.get('line')) is not None:
                self.assertGreaterEqual(line_no, 1, msg=f'{case_id}:{field}')
                self.assertLessEqual(
                    line_no, len(raw_lines), msg=f'{case_id}:{field}'
                )
                self.assertTrue(
                    raw_lines[line_no - 1].strip(),
                    msg=f'{case_id}:{field} points to blank line {line_no}',
                )

          result = lint_prose.lint_text(
              text,
              filename=case['file'],
              profile=case.get('profile', 'human-doc'),
              syntax=case.get('syntax', 'auto'),
              strict=bool(case.get('strict', False)),
              style_as_info=bool(case.get('style_as_info', False)),
              glossary=tuple(case.get('glossary', ())),
              overlay_dir=empty_dir,
              use_vale=False,
              use_harper=False,
              use_user_glossary=False,
          )
          if 'expect_ok_structural' in case:
            self.assertEqual(
                result.ok,
                case['expect_ok_structural'],
                msg=f'{case_id}: {result.findings!r}',
            )
          assert_corpus_expectations(
              self,
              case_id,
              result.findings,
              must_flag=case.get('structural_must_flag', []),
              must_not_flag=case.get('structural_must_not_flag', []),
              must_not_flag_lines=case.get(
                  'structural_must_not_flag_lines', []
              ),
          )


class SurfaceProfilesAndOverlayRegistrationTest(unittest.TestCase):

  def _lint_base(
      self,
      text: str,
      *,
      profile: str,
      strict: bool = False,
      safety_only: bool = False,
      style_as_info: bool = False,
  ) -> models.LintResult:
    compiled = config.parse_config(_load_base_data())
    return lint_prose.lint_text(
        text,
        filename='sample.md',
        profile=profile,
        strict=strict,
        safety_only=safety_only,
        style_as_info=style_as_info,
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
        config=compiled,
    )

  def test_all_base_profiles_compile_and_expose_expected_settings(self):
    compiled = config.parse_config(_load_base_data())
    self.assertEqual(
        frozenset(compiled.profiles),
        models.SUPPORTED_PROFILES,
    )
    non_tech = compiled.profiles['non-technical']
    self.assertTrue(non_tech.backtick_density.enabled)
    self.assertEqual(non_tech.backtick_density.min_words, 10)
    self.assertEqual(non_tech.backtick_density.warn_per_100w, 0.5)
    self.assertEqual(non_tech.backtick_density.error_per_100w, 1.0)
    self.assertEqual(non_tech.backtick_density.max_per_sentence, 2)
    self.assertTrue(non_tech.nested_list.enabled)
    self.assertEqual(non_tech.nested_list.max_depth, 1)
    self.assertIs(non_tech.footnote_integrity.mode, models.FootnoteMode.BAN_ALL)
    self.assertTrue(non_tech.acronyms.enabled)

    for profile in ('chat', 'review'):
      with self.subTest(profile=profile):
        cfg = compiled.profiles[profile]
        self.assertFalse(cfg.backtick_density.enabled)
        self.assertTrue(cfg.nested_list.enabled)
        self.assertEqual(cfg.nested_list.max_depth, 1)
        self.assertIs(cfg.footnote_integrity.mode, models.FootnoteMode.BAN_ALL)
        self.assertEqual(cfg.vale_disabled_rules, ('cashpw.Headings',))
        self.assertFalse(cfg.acronyms.enabled)

    for profile in ('agent-spec', 'notes'):
      with self.subTest(profile=profile):
        cfg = compiled.profiles[profile]
        self.assertFalse(cfg.backtick_density.enabled)
        self.assertFalse(cfg.nested_list.enabled)
        self.assertIs(cfg.footnote_integrity.mode, models.FootnoteMode.VALIDATE)
        self.assertFalse(cfg.acronyms.enabled)
    self.assertEqual(compiled.profiles['agent-spec'].vale_disabled_rules, ())
    self.assertEqual(
        compiled.profiles['notes'].vale_disabled_rules, ('cashpw.Headings',)
    )

  def test_non_technical_density_nested_list_footnotes_and_acronyms(self):
    single_token = 'The service returned `DEADLINE_EXCEEDED` once.\n'
    res_single = self._lint_base(single_token, profile='non-technical')
    self.assertNotIn('backtick-density', _rules(res_single))

    crowded = (
        'The rollout updates `alpha` and `beta` across the fleet for users.\n'
    )
    res_crowded = self._lint_base(crowded, profile='non-technical')
    self.assertIn('backtick-density', _rules(res_crowded))

    nested = '- Top item\n  - Nested item\n'
    res_nested = self._lint_base(nested, profile='non-technical')
    self.assertIn('nested-bullet-depth', _rules(res_nested))

    footnote = 'See note[^1].\n\n[^1]: Footnote text.\n'
    res_footnote = self._lint_base(footnote, profile='non-technical')
    self.assertIn('footnote-integrity', _rules(res_footnote))

    acronym = 'The ZQX metric rose last quarter.\n'
    res_acronym = self._lint_base(acronym, profile='non-technical')
    self.assertIn('unexpanded-acronym', _rules(res_acronym))

  def test_banned_details_tag_on_chat_review_and_non_technical(self):
    snippet = (
        'Summary.\n\n<details>\n\n<summary>More</summary>\n\n'
        'Body.\n\n</details>\n'
    )
    for profile in ('chat', 'review', 'non-technical'):
      with self.subTest(profile=profile):
        res = self._lint_base(snippet, profile=profile)
        self.assertFalse(res.ok)
        details_findings = _by_rule(res, 'banned-details-tag')
        self.assertTrue(details_findings)
        self.assertTrue(
            all(not finding.non_overridable for finding in details_findings)
        )

        res_safety = self._lint_base(snippet, profile=profile, safety_only=True)
        self.assertNotIn('banned-details-tag', _rules(res_safety))

        res_info = self._lint_base(snippet, profile=profile, style_as_info=True)
        self.assertFalse(res_info.ok)
        info_findings = _by_rule(res_info, 'banned-details-tag')
        self.assertTrue(info_findings)
        self.assertTrue(
            all(finding.severity == 'error' for finding in info_findings)
        )

    for profile in ('bug', 'human-doc', 'agent-spec', 'notes'):
      with self.subTest(allowed_profile=profile):
        res = self._lint_base(snippet, profile=profile)
        self.assertNotIn('banned-details-tag', _rules(res))

    fenced = 'Example:\n\n```html\n<details>\n</details>\n```\n'
    res_fenced = self._lint_base(fenced, profile='review')
    self.assertNotIn('banned-details-tag', _rules(res_fenced))

    inline_code = 'Please remove the `<details>` wrapper here.\n'
    res_inline = self._lint_base(inline_code, profile='review')
    self.assertNotIn('banned-details-tag', _rules(res_inline))

  def test_banned_heading_on_chat_and_review(self):
    heading = '## Context\n\nDirect explanation.\n'
    for profile in ('chat', 'review'):
      with self.subTest(profile=profile):
        res_non_strict = self._lint_base(heading, profile=profile)
        self.assertTrue(res_non_strict.ok)
        heading_findings = _by_rule(res_non_strict, 'banned-heading')
        self.assertEqual(len(heading_findings), 1)
        self.assertEqual(heading_findings[0].severity, 'warning')

        res = self._lint_base(heading, profile=profile, strict=True)
        self.assertFalse(res.ok)
        self.assertIn('banned-heading', _rules(res))

    for profile in ('human-doc', 'non-technical', 'agent-spec', 'notes'):
      with self.subTest(allowed_profile=profile):
        res = self._lint_base(heading, profile=profile)
        self.assertNotIn('banned-heading', _rules(res))

    fenced = '```python\n# comment\nx = 1\n```\n'
    res_fenced = self._lint_base(fenced, profile='chat')
    self.assertNotIn('banned-heading', _rules(res_fenced))

  def test_review_prefix_prefer_nit_over_minor_and_bare_done_clean(self):
    res_done = self._lint_base('Done.\n', profile='review', strict=True)
    self.assertTrue(res_done.ok, msg=str(res_done.findings))
    self.assertEqual(res_done.findings, ())

    res_nit = self._lint_base(
        'nit: rename `foo` to `bar` for clarity.\n',
        profile='review',
        strict=True,
    )
    self.assertTrue(res_nit.ok, msg=str(res_nit.findings))
    self.assertEqual(res_nit.findings, ())

    minor_text = 'minor: rename `foo` to `bar` for clarity.\n'
    res_minor_non_strict = self._lint_base(minor_text, profile='review')
    self.assertTrue(res_minor_non_strict.ok)
    self.assertEqual(_rules(res_minor_non_strict), ['prefer-nit-prefix'])
    self.assertEqual(res_minor_non_strict.findings[0].severity, 'warning')

    res_minor = self._lint_base(minor_text, profile='review', strict=True)
    self.assertFalse(res_minor.ok)
    self.assertEqual(_rules(res_minor), ['prefer-nit-prefix'])
    self.assertEqual(res_minor.findings[0].severity, 'warning')

    res_other = self._lint_base('minor: note to self.\n', profile='notes')
    self.assertNotIn('prefer-nit-prefix', _rules(res_other))

  def test_backticked_prose_profile_scoping(self):
    snippet = 'Returned `HTTP 503` at `P99` for `12%` of traffic.\n'
    for profile in ('non-technical', 'chat', 'review'):
      with self.subTest(flagged_profile=profile):
        res = self._lint_base(snippet, profile=profile)
        self.assertEqual(len(_by_rule(res, 'backticked-prose')), 3)
    for profile in ('agent-spec', 'notes'):
      with self.subTest(allowed_profile=profile):
        res = self._lint_base(snippet, profile=profile)
        self.assertNotIn('backticked-prose', _rules(res))

  def test_exclude_profiles_inherited_by_overlay_profiles_and_conflict_rejected(
      self,
  ):
    overlay_data: dict[str, object] = {
        'profiles': {
            'custom-docs': {
                'nested_list': {'enabled': True, 'max_depth': 2},
            }
        },
        'safety_patterns': [{
            'rule': 'scoped-leak',
            'pattern': 'INTERNAL_SPEC',
            'scope': 'raw_and_urls',
            'exclude_profiles': ['agent-spec', 'notes'],
            'profile_overrides': {
                'human-doc': {'scope': 'non_for_agents'},
            },
        }],
    }
    compiled = config.parse_config(_load_base_data(), overlay_data)
    res = lint_prose.lint_text(
        'Returned `HTTP 503` at `P99` for `12%` of traffic.\n',
        profile='custom-docs',
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
        config=compiled,
    )
    flagged = [finding.match for finding in _by_rule(res, 'backticked-prose')]
    self.assertEqual(flagged, ['HTTP 503', 'P99', '12%'])

    for_agents_leak = '## For agents\n\nSee INTERNAL_SPEC.\n'
    res_overridden = lint_prose.lint_text(
        for_agents_leak,
        profile='human-doc',
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
        config=compiled,
    )
    self.assertNotIn('scoped-leak', _rules(res_overridden))

    res_remaining = lint_prose.lint_text(
        for_agents_leak,
        profile='custom-docs',
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
        config=compiled,
    )
    self.assertIn('scoped-leak', _rules(res_remaining))

    for excluded in ('agent-spec', 'notes'):
      with self.subTest(excluded_profile=excluded):
        res_excluded = lint_prose.lint_text(
            for_agents_leak,
            profile=excluded,
            use_vale=False,
            use_harper=False,
            use_user_glossary=False,
            config=compiled,
        )
        self.assertNotIn('scoped-leak', _rules(res_excluded))

    bad_overlay: dict[str, object] = {
        'safety_patterns': [{
            'rule': 'conflicting-profiles',
            'pattern': 'secret',
            'profiles': ['human-doc'],
            'exclude_profiles': ['notes'],
        }]
    }
    with self.assertRaisesRegex(
        ValueError, 'both "profiles" and "exclude_profiles"'
    ):
      config.parse_config(_load_base_data(), bad_overlay)

    bad_exclude: dict[str, object] = {
        'backticked_prose_patterns': [{
            'pattern': 'foo',
            'exclude_profiles': ['no-such-profile'],
        }]
    }
    with self.assertRaisesRegex(ValueError, 'Unknown profile'):
      config.parse_config(_load_base_data(), bad_exclude)

  def test_parse_config_profile_validation_and_omitted_bug_defaults(self):
    invalid_cases: tuple[tuple[str, dict[str, object], str], ...] = (
        ('empty_profiles', {'profiles': {}}, 'at least one profile'),
        ('blank_profile_name', {'profiles': {'': {}}}, 'Invalid profile name'),
        (
            'padded_profile_name',
            {'profiles': {' human-doc ': {}}},
            'Invalid profile name',
        ),
        (
            'non_mapping_profile',
            {'profiles': {'human-doc': 'invalid'}},
            'must be a mapping',
        ),
    )
    for case_name, raw_data, pattern in invalid_cases:
      with self.subTest(case=case_name):
        with self.assertRaisesRegex(ValueError, pattern):
          config.parse_config(raw_data)

    no_bug_config = config.parse_config({
        'profiles': {'custom': {}},
        'dismissive_triage_patterns': [{
            'pattern': r'\btrivial\b',
            'message': 'Avoid dismissive phrasing.',
        }],
        'shortlink_collision_prefixes': ['docs'],
    })
    self.assertEqual(
        no_bug_config.dismissive_triage_patterns[0].profiles, frozenset()
    )
    self.assertIsNotNone(no_bug_config.shortlink_collisions)
    assert no_bug_config.shortlink_collisions is not None
    self.assertEqual(no_bug_config.shortlink_collisions.profiles, frozenset())

  def test_dynamic_overlay_registered_profile_and_cli_validation(self):
    overlay_data: dict[str, object] = {
        'profiles': {
            'custom-docs': {
                'nested_list': {'enabled': True, 'max_depth': 2},
                'footnote_integrity': {'enabled': True, 'ban_all': False},
            }
        },
        'safety_patterns': [{
            'rule': 'custom-secret',
            'pattern': 'SECRET_TOKEN',
            'scope': 'raw_and_urls',
            'profiles': ['custom-docs'],
        }],
    }
    base_compiled = config.parse_config(_load_base_data())
    compiled = config.parse_config(_load_base_data(), overlay_data)
    self.assertIn('custom-docs', compiled.profiles)

    masked_doc = mask_inline.mask_markdown(
        'Contains SECRET_TOKEN here.\n', 'doc.md'
    )
    doc_findings = engine.lint_document(
        masked_doc, compiled, profile='custom-docs'
    )
    self.assertEqual(
        [finding.rule for finding in doc_findings], ['custom-secret']
    )
    with self.assertRaisesRegex(ValueError, "Unknown profile 'custom-docs'"):
      engine.lint_document(masked_doc, base_compiled, profile='custom-docs')

    res = lint_prose.lint_text(
        'Contains SECRET_TOKEN here.\n',
        profile='custom-docs',
        use_vale=False,
        use_harper=False,
        use_user_glossary=False,
        config=compiled,
    )
    self.assertFalse(res.ok)
    self.assertEqual(_rules(res), ['custom-secret'])

    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      empty_dir = os.path.join(tmp_dir, 'empty')
      os.makedirs(overlay_dir)
      os.makedirs(empty_dir)
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as f:
        json.dump(overlay_data, f)
      sample = os.path.join(tmp_dir, 'doc.md')
      with open(sample, 'w', encoding='utf-8') as f:
        f.write('Clean document.\n')

      stdout_buf = io.StringIO()
      stderr_buf = io.StringIO()
      with (
          mock.patch.object(sys, 'stdout', stdout_buf),
          mock.patch.object(sys, 'stderr', stderr_buf),
      ):
        code = lint_prose.main([
            '--profile=custom-docs',
            '--no-vale',
            '--no-harper',
            f'--overlay={overlay_dir}',
            sample,
        ])
      self.assertEqual(code, 0, msg=stderr_buf.getvalue())

      err_buf = io.StringIO()
      with (
          mock.patch.object(sys, 'stdout', io.StringIO()),
          mock.patch.object(sys, 'stderr', err_buf),
      ):
        missing_code = lint_prose.main([
            '--profile=custom-docs',
            '--no-vale',
            '--no-harper',
            f'--overlay={empty_dir}',
            sample,
        ])
      self.assertEqual(missing_code, 2)
      self.assertIn('Unknown profile', err_buf.getvalue())
      self.assertIn('custom-docs', err_buf.getvalue())


class HarperBackendTest(unittest.TestCase):

  def test_harper_config_parsing_defaults_merge_and_validation(self):
    base = _load_base_data()
    compiled = config.parse_config(base)
    self.assertEqual(compiled.harper_dialect, 'American')
    self.assertEqual(
        compiled.harper_disabled_rules,
        (
            'UseTitleCase',
            'UseEllipsisCharacter',
            'Dashes',
            'NumericRangeEnDash',
        ),
    )
    self.assertEqual(compiled.harper_bin_names, ())
    self.assertEqual(compiled.harper_mask_patterns, ())
    for profile_name in models.SUPPORTED_PROFILES:
      self.assertEqual(
          compiled.profiles[profile_name].harper_disabled_rules, ()
      )

    overlay: dict[str, object] = {
        'harper_dialect': 'British',
        'harper_disabled_rules': ['UseTitleCase', 'OxfordComma'],
        'harper_bin_names': ['alt-harper', 'alt-harper', 'harper-v3'],
        'harper_mask_patterns': [
            r'(?<![/\w.])short/[A-Za-z0-9._-]+',
            {'pattern': r'\bref/\d+\b', 'ignorecase': True},
        ],
        'profiles': {
            'notes': {
                'harper_disabled_rules': ['LongSentences', 'longsentences']
            }
        },
    }
    merged = config.parse_config(base, overlay)
    self.assertEqual(merged.harper_dialect, 'British')
    self.assertEqual(
        merged.harper_disabled_rules,
        (
            'UseTitleCase',
            'UseEllipsisCharacter',
            'Dashes',
            'NumericRangeEnDash',
            'OxfordComma',
        ),
    )
    self.assertEqual(merged.harper_bin_names, ('alt-harper', 'harper-v3'))
    self.assertEqual(len(merged.harper_mask_patterns), 2)
    self.assertTrue(merged.harper_mask_patterns[0].search('See short/abc-1'))
    self.assertTrue(merged.harper_mask_patterns[1].search('See REF/42'))
    self.assertEqual(
        merged.profiles['notes'].harper_disabled_rules, ('LongSentences',)
    )

    for bad_dialect in ('', '   ', '-American', 'en US', 123):
      with self.subTest(bad_dialect=bad_dialect):
        with self.assertRaisesRegex(ValueError, 'harper_dialect'):
          config.parse_config(base, {'harper_dialect': bad_dialect})

    for bad_rules in (
        'UseTitleCase',
        [''],
        ['Use,Title'],
        ['-UseTitleCase'],
        ['Use Title'],
        [42],
    ):
      with self.subTest(bad_rules=bad_rules):
        with self.assertRaisesRegex(ValueError, 'harper_disabled_rules'):
          config.parse_config(base, {'harper_disabled_rules': bad_rules})

    for bad_bins in ('alt-harper', ['bin/harper'], ['..'], ['my harper'], [7]):
      with self.subTest(bad_bins=bad_bins):
        with self.assertRaisesRegex(ValueError, 'harper_bin_names'):
          config.parse_config(base, {'harper_bin_names': bad_bins})

    for bad_masks in ('short/', ['[unclosed'], [''], [123]):
      with self.subTest(bad_masks=bad_masks):
        with self.assertRaisesRegex(
            ValueError, 'harper_mask_patterns|regex|Pattern|pattern'
        ):
          config.parse_config(base, {'harper_mask_patterns': bad_masks})

  def test_resolve_harper_binary_overrides_and_fallbacks(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      home_dir = os.path.join(tmp_dir, 'home')
      local_bin = os.path.join(home_dir, '.local', 'bin')
      path_dir = os.path.join(tmp_dir, 'path_bin')
      os.makedirs(local_bin)
      os.makedirs(path_dir)

      explicit_bin = _make_exec(os.path.join(tmp_dir, 'explicit-harper'))
      env_bin = _make_exec(os.path.join(home_dir, 'env-harper'))
      fallback_path_bin = _make_exec(os.path.join(path_dir, 'alt-harper'))
      fallback_local_bin = _make_exec(os.path.join(local_bin, 'local-harper'))
      non_exec = os.path.join(tmp_dir, 'not-exec')
      with open(non_exec, 'w', encoding='utf-8') as file_obj:
        file_obj.write('not executable\n')

      base_env = {'HOME': home_dir, 'PATH': path_dir}
      with mock.patch.dict(os.environ, base_env, clear=True):
        self.assertEqual(
            harper.resolve_harper_binary(
                explicit_bin, fallback_names=('alt-harper',)
            ),
            explicit_bin,
        )
        self.assertIsNone(
            harper.resolve_harper_binary(
                non_exec, fallback_names=('alt-harper',)
            )
        )
        self.assertEqual(
            harper.describe_rejected_harper_override(non_exec),
            f'harper_bin={non_exec} is not an executable file',
        )
        self.assertEqual(
            harper.describe_rejected_harper_override(''),
            "harper_bin='' is not an executable file",
        )

        os.environ['LINT_PROSE_HARPER_BIN'] = ' ~/env-harper '
        self.assertEqual(
            harper.resolve_harper_binary(fallback_names=('alt-harper',)),
            env_bin,
        )
        self.assertEqual(harper.describe_rejected_harper_override(), '')

        os.environ['LINT_PROSE_HARPER_BIN'] = non_exec
        self.assertIsNone(
            harper.resolve_harper_binary(fallback_names=('alt-harper',))
        )
        self.assertEqual(
            harper.describe_rejected_harper_override(),
            f'LINT_PROSE_HARPER_BIN={non_exec} is not an executable file',
        )

        os.environ['LINT_PROSE_HARPER_BIN'] = '   '
        self.assertEqual(
            harper.resolve_harper_binary(
                fallback_names=('alt-harper', 'local-harper')
            ),
            fallback_path_bin,
        )
        self.assertEqual(
            harper.resolve_harper_binary(
                fallback_names=('missing', 'local-harper')
            ),
            fallback_local_bin,
        )

        local_harper = _make_exec(os.path.join(local_bin, 'harper-cli'))
        self.assertEqual(
            harper.resolve_harper_binary(fallback_names=('alt-harper',)),
            local_harper,
        )
        path_harper = _make_exec(os.path.join(path_dir, 'harper-cli'))
        self.assertEqual(
            harper.resolve_harper_binary(fallback_names=('alt-harper',)),
            path_harper,
        )

        os.remove(path_harper)
        os.remove(local_harper)
        overlay_dir = os.path.join(tmp_dir, 'overlay')
        os.makedirs(overlay_dir)
        with open(
            os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
        ) as overlay_file:
          json.dump({'harper_bin_names': ['alt-harper']}, overlay_file)
        invoked_bins: list[str] = []

        def _fake_run(cmd, **_kwargs):
          invoked_bins.append(cmd[0])
          return subprocess.CompletedProcess(
              cmd, 0, stdout='[{"file": "0000.md", "lints": []}]', stderr=''
          )

        with mock.patch.object(
            subprocess, 'run', autospec=True, side_effect=_fake_run
        ):
          result = lint_prose.lint_text(
              'Clean sentence.\n',
              overlay_dir=overlay_dir,
              use_vale=False,
              use_harper=True,
              use_user_glossary=False,
          )
        self.assertEqual(result.backends, ('structural', 'harper'))
        self.assertEqual(invoked_bins, [fallback_path_bin])

  def test_build_dictionary_words_filters_re2_and_expands_acronym_plurals(self):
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
    ])
    self.assertEqual(
        words,
        (
            'AcmeTool',
            'foo-bar',
            "don't",
            'AST',
            'ASTs',
            'RPC',
            'RPCs',
            'IO',
            'IOs',
            'A',
            'Acme3',
        ),
    )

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
    spans = mask_blocks.locate_cl_trailers_and_footers(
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
    line_starts = doc.line_starts

    def _span(line_no: int, match_str: str) -> tuple[int, dict[str, int]]:
      src_line = doc.source_lines[line_no - 1]
      col0 = src_line.index(match_str)
      start = line_starts[line_no - 1] + col0
      return (
          col0 + 1,
          {'char_start': start, 'char_end': start + len(match_str)},
      )

    lints = []
    cases = (
        # Leading indent Spaces -> suppressed.
        (1, 'Spaces', '    ', 'Leading indent'),
        # camelCase / PascalCase -> suppressed.
        (1, 'SpellCheck', 'camelCaseId', 'Unknown'),
        (1, 'SpellCheck', 'PascalCaseId', 'Unknown'),
        # LongSentences on list item -> suppressed.
        (1, 'LongSentences', '- Nested list item', 'Too long'),
        # Acronym PascalCase -> suppressed; 2-cap Shift-slip THe -> KEPT.
        (2, 'SpellCheck', 'HTTPServer', 'Unknown'),
        (2, 'SpellCheck', 'THe', 'Unknown'),
        # snake_case & adjacent snake subword -> suppressed; _typo_ -> KEPT.
        (2, 'SpellCheck', 'snake_case', 'Unknown'),
        (2, 'SpellCheck', 'barbaz', 'Unknown'),
        (2, 'SpellCheck', 'typo', 'Unknown'),
        # Genuine mid-line double space -> KEPT.
        (3, 'Spaces', '  ', 'Double space'),
        # LongSentences inside table -> suppressed.
        (6, 'LongSentences', '| A | Table cell text |', 'Too long'),
        # LongSentences in normal prose -> KEPT.
        (7, 'LongSentences', 'Regular paragraph sentence', 'Too long'),
    )
    for line_no, rule, matched, msg in cases:
      col, span = _span(line_no, matched)
      lints.append({
          'rule': rule,
          'line': line_no,
          'column': col,
          'matched_text': matched,
          'message': msg,
          'span': span,
          'suggestions': [],
      })

    payload = json.dumps([{'file': '0000.md', 'lints': lints}])
    findings = harper.parse_harper_json(payload, {'0000.md': doc})
    if findings is None:
      self.fail('Expected parsed Harper findings')
    self.assertEqual(
        [(f.line, f.rule, f.match) for f in findings],
        [
            (2, 'harper.SpellCheck', 'THe'),
            (2, 'harper.SpellCheck', 'typo'),
            (3, 'harper.Spaces', '  '),
            (7, 'harper.LongSentences', 'Regular paragraph sentence'),
        ],
    )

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

  def test_harper_batch_flags_dict_isolation_and_basename_collision(self):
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
      with open(file1, 'w', encoding='utf-8') as f1:
        f1.write('Line one teh typo.\nLine two a orange.\n')
      with open(file2, 'w', encoding='utf-8') as f2:
        f2.write('Second file teh typo.\n')

      # Deliberately return lints in reverse/rule order & exit code 1.
      fake_output = json.dumps([
          {
              'file': '0000.md',
              'lint_count': 2,
              'lints': [
                  {
                      'rule': 'The',
                      'line': 1,
                      'column': 10,
                      'matched_text': 'teh',
                      'message': 'Did you mean the?',
                      'suggestions': ['Replace with: "the"'],
                  },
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
                  {
                      'rule': 'The',
                      'line': 1,
                      'column': 13,
                      'matched_text': 'teh',
                      'message': 'Did you mean the?',
                      'suggestions': [],
                  },
              ],
          },
      ])
      fake_harper = _make_exec(os.path.join(tmp_dir, 'harper-cli'))
      seen_cmds: list[list[str]] = []
      seen_user_dicts: list[list[str]] = []
      seen_file_dict_is_dir: list[bool] = []
      seen_file_dict_entries: list[list[str] | None] = []
      seen_staged_contents: list[dict[str, str]] = []

      def _fake_harper_run(cmd, **_kwargs):
        argv = list(cmd[1:])
        user_dict_words: list[str] = []
        file_dict_is_dir = False
        file_dict_entries: list[str] | None = None
        staged_contents: dict[str, str] = {}
        idx = 0
        while idx < len(argv):
          arg = argv[idx]
          if arg == '--user-dict-path' and idx + 1 < len(argv):
            with open(argv[idx + 1], encoding='utf-8') as dict_f:
              user_dict_words = dict_f.read().splitlines()
            idx += 2
          elif arg == '--file-dict-path' and idx + 1 < len(argv):
            fdir = argv[idx + 1]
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
            if os.path.isfile(arg):
              with open(arg, encoding='utf-8') as staged_f:
                staged_contents[os.path.basename(arg)] = staged_f.read()
            idx += 1
        seen_cmds.append(list(cmd))
        seen_user_dicts.append(user_dict_words)
        seen_file_dict_is_dir.append(file_dict_is_dir)
        seen_file_dict_entries.append(file_dict_entries)
        seen_staged_contents.append(staged_contents)
        return subprocess.CompletedProcess(
            args=cmd,
            returncode=1,
            stdout=fake_output,
            stderr=(
                'Note: Using user dictionary at /tmp/d\n'
                'Error: Lints were found\n'
            ),
        )

      with (
          mock.patch.dict(os.environ, {'HOME': home_dir}, clear=False),
          mock.patch.object(
              subprocess, 'run', autospec=True, side_effect=_fake_harper_run
          ),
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
              (f.file, f.line, f.col, f.rule, f.severity, f.fix)
              for f in res.findings
          ],
          [
              (file1, 1, 10, 'harper.The', 'warning', 'Replace with: "the"'),
              (file1, 2, 10, 'harper.AnA', 'warning', 'Replace with: "an"'),
              (file2, 1, 13, 'harper.The', 'warning', ''),
          ],
      )
      self.assertEqual(len(seen_cmds), 1)
      self.assertEqual(seen_cmds[0][0], fake_harper)
      first_argv = seen_cmds[0][1:]
      self.assertIn('--no-parallel', first_argv)
      self.assertIn('--quiet', first_argv)
      self.assertEqual(first_argv[first_argv.index('--format') + 1], 'json')
      self.assertEqual(
          first_argv[first_argv.index('--dialect') + 1], 'American'
      )
      self.assertTrue(seen_file_dict_is_dir[0])
      self.assertEqual(seen_file_dict_entries[0], [])
      self.assertEqual(
          seen_staged_contents[0],
          {
              '0000.md': 'Line one teh typo.\nLine two a orange.',
              '0001.md': 'Second file teh typo.',
          },
      )
      self.assertIn('UserDictWord', seen_user_dicts[0])
      self.assertIn('CustomGlossary', seen_user_dicts[0])
      self.assertIn('OverlayWord', seen_user_dicts[0])
      self.assertIn('ACME', seen_user_dicts[0])
      self.assertIn('ACMEs', seen_user_dicts[0])
      self.assertIn('ASTs', seen_user_dicts[0])
      self.assertNotIn('(?i)RegexSkip', seen_user_dicts[0])

      # use_user_glossary=False isolates host ~/.config/harper-ls/dictionary.txt
      with (
          mock.patch.dict(os.environ, {'HOME': home_dir}, clear=False),
          mock.patch.object(
              subprocess, 'run', autospec=True, side_effect=_fake_harper_run
          ),
      ):
        lint_prose.lint_files(
            [file1],
            overlay_dir=overlay_dir,
            use_vale=False,
            use_harper=True,
            harper_bin=fake_harper,
            use_user_glossary=False,
        )
      self.assertEqual(len(seen_cmds), 2)
      self.assertNotIn('UserDictWord', seen_user_dicts[1])
      self.assertIn('OverlayWord', seen_user_dicts[1])
      self.assertEqual(
          seen_staged_contents[1],
          {'0000.md': 'Line one teh typo.\nLine two a orange.'},
      )

  def test_harper_errors_timeout_invalid_json_and_missing_binary(self):
    doc = lint_prose.mask_markdown('Clean sentence.\n', filename='a.md')
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_bin = _make_exec(os.path.join(tmp_dir, 'harper-cli'))

      with mock.patch.object(
          subprocess,
          'run',
          autospec=True,
          side_effect=subprocess.TimeoutExpired(cmd=[fake_bin], timeout=1.0),
      ):
        timeout_out = harper.run_harper_batch(
            ((doc, None),),
            harper_bin=fake_bin,
            use_user_glossary=False,
            timeout_s=1.0,
        )
      self.assertEqual(timeout_out.skip_reason, 'timeout')
      self.assertIn('timed out', timeout_out.detail)

      with mock.patch.object(
          subprocess,
          'run',
          autospec=True,
          return_value=subprocess.CompletedProcess(
              args=[fake_bin],
              returncode=1,
              stdout='',
              stderr=(
                  'Note: Using user dictionary at /tmp/d\n'
                  "Error: Invalid dialect 'bogus'\n"
              ),
          ),
      ):
        bad_dialect = harper.run_harper_batch(
            ((doc, None),), harper_bin=fake_bin, use_user_glossary=False
        )
      self.assertEqual(bad_dialect.skip_reason, 'execution_error')
      self.assertEqual(bad_dialect.detail, "Error: Invalid dialect 'bogus'")

      with mock.patch.object(
          subprocess,
          'run',
          autospec=True,
          return_value=subprocess.CompletedProcess(
              args=[fake_bin],
              returncode=1,
              stdout='not json error output',
              stderr='',
          ),
      ):
        exit1_non_json = harper.run_harper_batch(
            ((doc, None),), harper_bin=fake_bin, use_user_glossary=False
        )
      self.assertEqual(exit1_non_json.skip_reason, 'execution_error')

      with mock.patch.object(
          subprocess,
          'run',
          autospec=True,
          return_value=subprocess.CompletedProcess(
              args=[fake_bin], returncode=0, stdout='{broken', stderr=''
          ),
      ):
        bad_json = harper.run_harper_batch(
            ((doc, None),), harper_bin=fake_bin, use_user_glossary=False
        )
      self.assertEqual(bad_json.skip_reason, 'invalid_json')

      with mock.patch.object(
          subprocess,
          'run',
          autospec=True,
          side_effect=OSError('exec format error'),
      ):
        os_err = harper.run_harper_batch(
            ((doc, None),), harper_bin=fake_bin, use_user_glossary=False
        )
      self.assertEqual(os_err.skip_reason, 'execution_error')
      self.assertIn('exec format error', os_err.detail)

      # CLI stderr/JSON separation on rejected LINT_PROSE_HARPER_BIN.
      sample = os.path.join(tmp_dir, 'clean.md')
      with open(sample, 'w', encoding='utf-8') as sample_f:
        sample_f.write('Clean sentence.\n')
      bad_override = os.path.join(tmp_dir, 'missing-harper')
      out = io.StringIO()
      err = io.StringIO()
      with (
          mock.patch.dict(
              os.environ, {'LINT_PROSE_HARPER_BIN': bad_override}, clear=False
          ),
          mock.patch.object(sys, 'stdout', out),
          mock.patch.object(sys, 'stderr', err),
      ):
        rc = lint_prose.main(['--no-vale', '--format=json', sample])
      self.assertEqual(rc, 0)
      payload = json.loads(out.getvalue())
      self.assertEqual(
          payload['skipped_backends'], {'harper': 'binary_not_found'}
      )
      self.assertIn(
          'skipped harper (binary_not_found; LINT_PROSE_HARPER_BIN='
          f'{bad_override} is not an executable file)',
          err.getvalue(),
      )

  def test_harper_engine_disable_suppressions_style_as_info_and_safety(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      fake_json = json.dumps([{
          'file': '0000.md',
          'lints': [
              {
                  'rule': 'SpellCheck',
                  'line': 2,
                  'column': 1,
                  'matched_text': 'zxq',
                  'message': 'Spelling.',
                  'suggestions': [],
              },
              {
                  'rule': 'AnA',
                  'line': 5,
                  'column': 1,
                  'matched_text': 'a',
                  'message': 'Article.',
                  'suggestions': [],
              },
              {
                  'rule': 'The',
                  'line': 8,
                  'column': 1,
                  'matched_text': 'teh',
                  'message': 'Typo.',
                  'suggestions': [],
              },
          ],
      }])
      fake_harper = _make_exec(os.path.join(tmp_dir, 'harper-cli'))
      captured_harper_cmds: list[list[str]] = []

      def _fake_harper_run(cmd, **_kwargs):
        captured_harper_cmds.append(list(cmd))
        return subprocess.CompletedProcess(
            args=cmd, returncode=1, stdout=fake_json, stderr=''
        )

      doc_text = (
          '<!-- lint-prose: disable-next-line harper.SpellCheck -->\n'
          'zxq suppressed on line 2.\n\n'
          '<!-- vale off -->\n'
          'a orange stays active for harper on line 5.\n'
          '<!-- vale on -->\n\n'
          'teh typo on line 8.\n'
      )

      # 1. Suppressions + --disable forwarding + --style-as-info + --strict.
      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=_fake_harper_run
      ):
        res = lint_prose.lint_text(
            doc_text,
            overlay_dir=tmp_dir,
            use_vale=False,
            use_harper=True,
            harper_bin=fake_harper,
            use_user_glossary=False,
            disabled_rules=('harper.The',),
            strict=True,
        )
        soft = lint_prose.lint_text(
            doc_text,
            overlay_dir=tmp_dir,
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
          [(f.line, f.rule, f.severity) for f in res.findings],
          [(5, 'harper.AnA', 'warning')],
      )
      self.assertEqual(len(captured_harper_cmds), 2)
      self.assertEqual(captured_harper_cmds[0][0], fake_harper)
      first_argv = captured_harper_cmds[0][1:]
      ignore_val = first_argv[first_argv.index('--ignore') + 1]
      self.assertIn('The', ignore_val.split(','))
      self.assertIn('UseTitleCase', ignore_val.split(','))

      self.assertTrue(soft.ok)
      self.assertEqual(
          [(f.line, f.rule, f.severity) for f in soft.findings],
          [(5, 'harper.AnA', 'info')],
      )

      # 2. --disable=harper.X does not leak into Vale .vale.ini.
      fake_vale = _make_exec(os.path.join(tmp_dir, 'vale'))
      captured_ini: list[str] = []

      def _fake_vale_run(cmd, **_kwargs):
        ini_flag = next(arg for arg in cmd if arg.startswith('--config='))
        with open(ini_flag.split('=', 1)[1], encoding='utf-8') as ini_f:
          captured_ini.append(ini_f.read())
        return subprocess.CompletedProcess(cmd, 0, stdout='{}', stderr='')

      with mock.patch.object(
          subprocess, 'run', autospec=True, side_effect=_fake_vale_run
      ):
        lint_prose.lint_text(
            'Clean.\n',
            overlay_dir=tmp_dir,
            use_vale=True,
            vale_bin=fake_vale,
            use_harper=False,
            use_user_glossary=False,
            disabled_rules=('harper.SpellCheck', 'cashpw.Slop'),
        )
      self.assertEqual(len(captured_ini), 1)
      self.assertIn('cashpw.Slop = NO', captured_ini[0])
      self.assertNotIn('harper.SpellCheck', captured_ini[0])

      # 3. --no-harper and --safety-only skip Harper cleanly.
      with mock.patch.object(subprocess, 'run', autospec=True) as mock_run:
        no_harper = lint_prose.lint_text(
            doc_text,
            overlay_dir=tmp_dir,
            use_vale=False,
            use_harper=False,
            harper_bin=fake_harper,
            use_user_glossary=False,
        )
        safety = lint_prose.lint_text(
            'I hope this helps.\n',
            overlay_dir=tmp_dir,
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
      self.assertEqual(_rules(safety), ['chatbot-residue'])

      # 4. Email & commit masking plus CLI --no-harper and timeout export.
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
      self.assertEqual(
          commit_lines[:4], ['Fix parser', '', 'Body teh line.', '']
      )
      self.assertEqual(commit_lines[4:], ['', '', '', ''])

      sample = os.path.join(tmp_dir, 'sample.md')
      with open(sample, 'w', encoding='utf-8') as sample_f:
        sample_f.write('Clean sentence.\n')
      cli_out = io.StringIO()
      with (
          mock.patch.dict(
              os.environ, {'LINT_PROSE_HARPER_BIN': fake_harper}, clear=False
          ),
          mock.patch.object(sys, 'stdout', cli_out),
          mock.patch.object(subprocess, 'run', autospec=True) as mock_cli_run,
      ):
        rc = lint_prose.main(
            ['--no-vale', '--no-harper', '--format=json', sample]
        )
      mock_cli_run.assert_not_called()
      self.assertEqual(rc, 0)
      cli_payload = json.loads(cli_out.getvalue())
      self.assertEqual(cli_payload['backends'], ['structural'])
      self.assertEqual(cli_payload['skipped_backends'], {})


if __name__ == '__main__':
  unittest.main()
