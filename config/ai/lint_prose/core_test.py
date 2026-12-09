"""Hermetic pure-stdlib unit tests for the `lint_prose` package."""

import io
import json
import os
import subprocess
import sys
import tempfile
import textwrap
import unittest
from unittest import mock

from . import config
from . import engine
from . import lint_prose
from . import mask_blocks
from . import mask_inline
from . import models
from . import rules_cl
from . import rules_patterns
from . import vale


def _rules(result: models.LintResult) -> list[str]:
  return [finding.rule for finding in result.findings]


def _by_rule(result: models.LintResult, rule: str) -> list[models.Finding]:
  return [finding for finding in result.findings if finding.rule == rule]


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
    org_text = '* Heading\n#+BEGIN_SRC python\nvalue = "—"\n#+END_SRC\nProse.\n'
    doc = mask_inline.mask_org(org_text, filename='notes.org')
    self.assertEqual(len(doc.prose_lines), len(doc.source_lines))
    self.assertEqual(
        [len(line) for line in doc.prose_lines],
        [len(line) for line in doc.source_lines],
    )
    self.assertTrue(bool(doc.zones[2] & models.LineZone.FENCE))
    self.assertEqual(doc.prose_lines[2].strip(), '')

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
    result = lint_prose.lint_text(doc, use_vale=False)
    self.assertTrue(result.ok)
    self.assertEqual(result.findings, ())

  def test_multi_backtick_span_wraps_literal_html_comment(self):
    doc = (
        'Use `` `<!-- keep -->` `` to document comments.\n\n'
        'This em-dash — must still fire because the comment was in code.\n'
    )
    result = lint_prose.lint_text(doc, use_vale=False)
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
    result = lint_prose.lint_text(doc, use_vale=False)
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

    result = lint_prose.lint_text(text, use_vale=False)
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
        prose, profile='bug', use_vale=False, config=compiled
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
            'bug': {'vale_disabled_rules': ['cashpw.EmDash', 'cashpw.Slop']},
            'cl-desc': {'cl_hygiene': {'banned_headers': ['What?', 'Summary']}},
        },
        'shortlink_collision_prefixes': ['docs/', 'docs'],
        'shortlink_collision_profiles': ['bug', 'bug'],
        'footer_ignore_prefixes': ['TRAILER:', 'TRAILER:'],
        'required_final_footer_tags': ['TAG=ok', 'TAG=ok'],
    }
    compiled = config.parse_config(base, overlay)
    cl_hygiene = compiled.profiles['cl-desc'].cl_hygiene
    self.assertEqual(
        compiled.profiles['bug'].vale_disabled_rules,
        ('cashpw.EmDash', 'cashpw.Slop'),
    )
    self.assertEqual(cl_hygiene.footer_ignore_prefixes, ('TRAILER:',))
    self.assertEqual(cl_hygiene.required_final_footer_tags, ('TAG=ok',))
    self.assertIn('what?', cl_hygiene.banned_headers)
    self.assertIn('summary', cl_hygiene.banned_headers)
    shortlinks = compiled.shortlink_collisions
    if shortlinks is None:
      self.fail('Expected compiled shortlink_collisions config')
    self.assertEqual(shortlinks.profiles, frozenset({'bug'}))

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
        'canary text.\n', profile='human-doc', use_vale=False, config=compiled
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
      lint_prose.lint_text('Clean.\n', profile='nonexistent', use_vale=False)


class BacktickRulesTest(unittest.TestCase):

  def test_density_warning_threshold(self):
    words = ' '.join(['word'] * 120)
    result = lint_prose.lint_text(f'{words} `one` and `two`.\n', use_vale=False)
    density = _by_rule(result, 'backtick-density')
    self.assertEqual(len(density), 1)
    self.assertEqual(density[0].severity, 'warning')
    self.assertTrue(result.ok)

  def test_density_error_threshold(self):
    words = ' '.join(['word'] * 120)
    result = lint_prose.lint_text(
        f'{words} `one`, `two`, and `three`.\n', use_vale=False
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
        'Use `alpha`, `beta`, and `gamma` right here.\n', use_vale=False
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
    result = lint_prose.lint_text(doc, use_vale=False)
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

    result = lint_prose.lint_text(doc, use_vale=False)
    density = _by_rule(result, 'backtick-density')
    self.assertEqual(
        [(finding.line, finding.match) for finding in density],
        [
            (13, 'alpha'),
        ],
    )

  def test_backticked_prose_flags_plain_tokens(self):
    bad = 'Returned `HTTP 403` at `P95` affecting `12.5%` of traffic.\n'
    result = lint_prose.lint_text(bad, use_vale=False)
    matches = [
        finding.match for finding in _by_rule(result, 'backticked-prose')
    ]
    self.assertEqual(matches, ['HTTP 403', 'P95', '12.5%'])

  def test_backticked_prose_allows_flags_and_code_identifiers(self):
    clean = (
        'Flags `--status=403` and `HTTP_403` and `0` and `` `HTTP 403` `` '
        'stay clean.\n'
    )
    result = lint_prose.lint_text(clean, use_vale=False)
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
    result = lint_prose.lint_text(doc, use_vale=False)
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
    result = lint_prose.lint_text(doc, use_vale=False)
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
    result = lint_prose.lint_text(doc, use_vale=False)
    typo = _by_rule(result, 'typography')
    warnings = [
        finding.match for finding in typo if finding.severity == 'warning'
    ]
    errors = [finding.match for finding in typo if finding.severity == 'error']
    self.assertEqual(warnings, ['\U0001F680', '\u2705'])
    self.assertEqual(errors, ['\u201c', '\u201d', '$$x + y$$', '\\frac'])

  def test_multiline_display_math_block_vs_lone_shell_pid(self):
    doc = 'Current shell PID $$ is logged.\n\n$$\na + b = c\n$$\n'
    result = lint_prose.lint_text(doc, use_vale=False)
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
    result = lint_prose.lint_text(clean, use_vale=False)
    self.assertEqual(_by_rule(result, 'bold-colon-wall'), [])

  def test_bold_colon_wall_consecutive_error(self):
    wall = (
        '## Findings\n\n'
        '- **One:** First item.\n'
        '- **Two**: Second item.\n'
        '- **Three:** Third item.\n'
        '- **Four:** Fourth item.\n'
    )
    result = lint_prose.lint_text(wall, use_vale=False)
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
    result = lint_prose.lint_text(doc, use_vale=False)
    findings = _by_rule(result, 'bold-colon-wall')
    self.assertEqual(
        [(finding.line, finding.severity) for finding in findings],
        [(3, 'warning'), (8, 'warning')],
    )
    self.assertIn(
        'unordered list items use bold-colon leads', findings[0].message
    )
    self.assertIn('Entire paragraph is wrapped in bold', findings[1].message)

  def test_footnote_integrity_valid_human_doc(self):
    valid = (
        'First claim[^a] stands alone.\n\n'
        '[^a]: Supported by second note[^b].\n'
        '[^b]: Chain reference counts as used.\n'
        '[linkref]: https://example.com/docs\n'
    )
    result = lint_prose.lint_text(valid, profile='human-doc', use_vale=False)
    self.assertEqual(_by_rule(result, 'footnote-integrity'), [])

  def test_footnote_integrity_flags_duplicate_missing_and_orphan(self):
    broken = (
        'Repeat[^dup] and again[^dup] plus missing[^undef].\n\n'
        '[^dup]: First def.\n'
        '[^dup]: Second def.\n'
        '[^orphan]: Never cited.\n'
    )
    result = lint_prose.lint_text(broken, profile='human-doc', use_vale=False)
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
        result = lint_prose.lint_text(doc, profile=profile, use_vale=False)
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
    result = lint_prose.lint_text(clean, profile='bug', use_vale=False)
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
    result = lint_prose.lint_text(bad, profile='bug', use_vale=False)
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
    result = lint_prose.lint_text(doc, profile='bug', use_vale=False)
    self.assertEqual(_by_rule(result, 'details-layer'), [])

  def test_details_layer_flags_code_only_summary_and_ignores_code_tag(self):
    doc = (
        'Use `<details><summary>` when folding.\n\n'
        '<details>\n\n'
        '<summary>See `flag_name`</summary>\n\n'
        'Body.\n\n'
        '</details>\n'
    )
    result = lint_prose.lint_text(doc, profile='bug', use_vale=False)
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
        cl_text, profile='cl-desc', use_vale=False, config=compiled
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
    result = lint_prose.lint_text(bad, profile='cl-desc', use_vale=False)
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
    result = lint_prose.lint_text(doc, profile='cl-desc', use_vale=False)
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
        bad_cl, profile='cl-desc', use_vale=False, config=compiled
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
    full = lint_prose.lint_text(doc, use_vale=False)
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
        bug_doc, profile='bug', use_vale=False, config=compiled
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
        doc, profile='human-doc', use_vale=False, config=compiled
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
    result = lint_prose.lint_text(doc_text, use_vale=False)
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

  def test_org_file_skips_markdown_structural_checks(self):
    org_doc = (
        '* Heading with *stars* and =verbatim=\n\n'
        '#+BEGIN_SRC python\n'
        'x = "— foo---bar"\n'
        '#+END_SRC\n\n'
        'Prose with https://example.org/?utm_source=openai and foo---bar.\n'
        'Stray nbsp\u00a0here and Unicode — dash.\n'
    )
    result = lint_prose.lint_text(org_doc, filename='notes.org', use_vale=False)
    self.assertEqual(_rules(result), ['ai-url-leak', 'typography', 'em-dash'])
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
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(7, 'chatbot-residue'), (7, 'dismissive-triage')],
    )


class ValeAndEngineTest(unittest.TestCase):

  def test_render_vale_ini_with_vocab_and_disabled_rules(self):
    ini = vale.render_vale_ini(
        enabled_styles=('cashpw', 'work'),
        vocab_names=('work',),
        disabled_rules=('cashpw.EmDash', 'cashpw.Acronyms'),
    )
    self.assertEqual(
        ini,
        textwrap.dedent("""\
            StylesPath = styles
            MinAlertLevel = suggestion
            Vocab = work

            [*]
            BasedOnStyles = cashpw, work
            cashpw.EmDash = NO
            cashpw.Acronyms = NO
        """),
    )

  def test_render_vale_ini_without_vocab(self):
    ini = vale.render_vale_ini(
        enabled_styles=('cashpw',),
        vocab_names=(),
        disabled_rules=('cashpw.EmDash',),
    )
    self.assertNotIn('Vocab =', ini)
    self.assertIn('BasedOnStyles = cashpw\n', ini)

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
            'Clean.\n', use_vale=False, overlay_dir=overlay, config=compiled
        )
      with self.assertRaisesRegex(ValueError, 'Cannot specify both config'):
        lint_prose.lint_files(
            ['-'], use_vale=False, overlay_dir=overlay, config=compiled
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
            'Clean.\n', use_vale=True, vale_bin=fake_vale, config=compiled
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
            paths, use_vale=True, vale_bin=fake_vale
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
            paths, use_vale=True, vale_bin=fake_vale
        )
      self.assertEqual(exec_err_calls, 1)
      self.assertEqual(err_res.backends, ('structural',))
      self.assertEqual(
          err_res.skipped_backends['vale'],
          f'execution_error: {paths[0]}: invalid style',
      )

  def test_missing_vale_binary_and_styles_degrade_gracefully(self):
    res_missing_bin = lint_prose.lint_text(
        'Clean sentence.\n', use_vale=True, vale_bin='/nonexistent/vale'
    )
    self.assertEqual(res_missing_bin.backends, ('structural',))
    self.assertEqual(
        dict(res_missing_bin.skipped_backends), {'vale': 'binary_not_found'}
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
    non_strict = lint_prose.lint_text(warning_doc, strict=False, use_vale=False)
    strict_res = lint_prose.lint_text(warning_doc, strict=True, use_vale=False)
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
        rc_default = lint_prose.main(['--no-vale', '--format=json', sample])
      with mock.patch.object(sys, 'stdout', out_strict):
        rc_strict = lint_prose.main(
            ['--no-vale', '--strict', '--format=json', sample]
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
          ('invalid_config', [f'--overlay={bad_overlay}', '--no-vale', sample]),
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
        rc = lint_prose.main(['--format=json', sample])
      self.assertEqual(rc, 0)
      payload = json.loads(out.getvalue())
      self.assertEqual(
          payload['skipped_backends'], {'vale': 'binary_not_found'}
      )
      self.assertIn('skipped vale (binary_not_found)', err.getvalue())

  def test_format_result_text_and_json_multi_file(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      file_a = os.path.join(tmp_dir, 'a.md')
      file_b = os.path.join(tmp_dir, 'b.md')
      with open(file_a, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Line — one.\n')
      with open(file_b, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Status `HTTP 403` here.\n')

      result = lint_prose.lint_files([file_b, file_a], use_vale=False)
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

    clean_res = lint_prose.lint_text('Clean.\n', use_vale=False)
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


if __name__ == '__main__':
  unittest.main()
