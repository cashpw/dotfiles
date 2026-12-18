"""Pure-stdlib tests for config parsing, overlays, glossary, and binaries."""

import copy
import json
import os
import tempfile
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


def _rules(result: models.LintResult) -> list[str]:
  return [finding.rule for finding in result.findings]


def _by_rule(result: models.LintResult, rule: str) -> list[models.Finding]:
  return [finding for finding in result.findings if finding.rule == rule]


class ConfigParsingTest(unittest.TestCase):

  def test_unknown_pattern_scope_raises_value_error(self):
    # Unknown pattern scopes fail fast during config compilation.
    base = test_support.load_base_data()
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
    base = test_support.load_base_data()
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
    base = test_support.load_base_data()
    bad_overlay: dict[str, object] = {
        'safety_patterns': [{
            'rule': 'bad-profile',
            'pattern': 'secret',
            'profile_overrides': {'unknown-profile': {'scope': 'raw'}},
        }]
    }
    with self.assertRaisesRegex(ValueError, 'Unknown profile'):
      config.parse_config(base, bad_overlay)

  def test_validate_profile_suggests_close_match(self):
    with self.assertRaisesRegex(
        ValueError,
        r"Unknown profile 'human-docs'; expected one of .*; "
        r"did you mean 'human-doc'\?$",
    ):
      config.validate_profile('human-docs')

  def test_validate_profile_omits_suggestion_without_close_match(self):
    with self.assertRaises(ValueError) as raised:
      config.validate_profile('zzzz')
    self.assertIn("Unknown profile 'zzzz'", str(raised.exception))
    self.assertNotIn('did you mean', str(raised.exception))

  def test_invalid_regex_raises_value_error(self):
    base = test_support.load_base_data()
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
    compiled = test_support.compile_test_config(overlay)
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
    self.assertIsNotNone(shortlinks)
    self.assertEqual(shortlinks.profiles, frozenset({'bug'}))

  def test_vale_bin_names_and_new_structural_config_validation(self):
    base = test_support.load_base_data()
    compiled = test_support.base_config()
    self.assertEqual(compiled.vale_bin_names, ())
    self.assertTrue(compiled.profiles['human-doc'].nested_list.enabled)
    self.assertEqual(compiled.profiles['human-doc'].nested_list.max_depth, 2)
    self.assertFalse(compiled.profiles['bug'].nested_list.enabled)
    self.assertFalse(compiled.profiles['cl-desc'].nested_list.enabled)
    for profile_name in ('human-doc', 'bug', 'cl-desc'):
      self.assertTrue(compiled.profiles[profile_name].bold_label_echo.enabled)
      self.assertTrue(compiled.profiles[profile_name].list_lead_count.enabled)
    self.assertFalse(compiled.profiles['agent-spec'].list_lead_count.enabled)

    clamped = test_support.compile_test_config(
        {'profiles': {'human-doc': {'nested_list': {'max_depth': 0}}}}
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
          {'profiles': {'human-doc': {'list_lead_count': {'enabled': 'yes'}}}},
      )
    with self.assertRaisesRegex(ValueError, 'enabled'):
      config.parse_config(
          base,
          {'profiles': {'human-doc': {'nested_list': {'enabled': 'true'}}}},
      )

  def test_profile_overrides_shares_regex_and_applies_per_profile_scopes(self):
    compiled = test_support.synthetic_overlay_config()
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
    base = test_support.load_base_data()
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
    res = test_support.lint_structural(
        'canary text.\n', profile='human-doc', config=compiled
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
    base = test_support.load_base_data()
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
    base = test_support.load_base_data()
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
    base = test_support.load_base_data()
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
    res = test_support.lint_structural(
        'Fix parser\n\nSee `symbol` in body.\n',
        profile='cl-desc',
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
    base = test_support.load_base_data()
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

    for bad_template in (
        'Bad {nope}.',
        'Bad {limit:d}.',
        'Bad {count.nope}.',
        'Bad {count[0]}.',
    ):
      with self.subTest(template=bad_template):
        with self.assertRaisesRegex(ValueError, 'invalid message template'):
          config.parse_config(
              base,
              {
                  'profiles': {
                      'review': {
                          'short_prose_limits': {
                              'pattern_counts': [{
                                  'pattern': r'ref/\d+',
                                  'message': bad_template,
                              }]
                          }
                      }
                  }
              },
          )

  def test_footnote_mode_enum_parsing_and_conflict_rejection(self):
    base = test_support.load_base_data()
    compiled = test_support.base_config()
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
      test_support.lint_structural('Clean.\n', profile='nonexistent')

  def test_harper_config_defaults_and_overlay_merge(self):
    compiled = test_support.base_config()
    self.assertEqual(compiled.harper_dialect, 'American')
    self.assertEqual(
        compiled.harper_disabled_rules,
        (
            'UseTitleCase',
            'UseEllipsisCharacter',
            'Dashes',
            'NumericRangeEnDash',
            'ExpandConfiguration',
            'ExpandMemoryShorthands',
            'ExpandTimeShorthands',
            'ExpandDependencies',
            'ExpandStandardInputAndOutput',
        ),
    )
    self.assertEqual(compiled.harper_bin_names, ())
    self.assertEqual(len(compiled.harper_mask_patterns), 6)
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
    merged = test_support.compile_test_config(overlay)
    self.assertEqual(merged.harper_dialect, 'British')
    self.assertEqual(
        merged.harper_disabled_rules,
        (
            'UseTitleCase',
            'UseEllipsisCharacter',
            'Dashes',
            'NumericRangeEnDash',
            'ExpandConfiguration',
            'ExpandMemoryShorthands',
            'ExpandTimeShorthands',
            'ExpandDependencies',
            'ExpandStandardInputAndOutput',
            'OxfordComma',
        ),
    )
    self.assertEqual(merged.harper_bin_names, ('alt-harper', 'harper-v3'))
    self.assertEqual(len(merged.harper_mask_patterns), 6 + 2)
    self.assertTrue(merged.harper_mask_patterns[-2].search('See short/abc-1'))
    self.assertTrue(merged.harper_mask_patterns[-1].search('See REF/42'))
    self.assertEqual(
        merged.profiles['notes'].harper_disabled_rules, ('LongSentences',)
    )

  def test_base_harper_mask_patterns_mask_technical_tokens(self):
    patterns = test_support.base_config().harper_mask_patterns
    cases = (
        ('See README.md now', 'README.md'),
        ('At 2026-12-12T12:34:56Z it ran', '2026-12-12T12:34:56Z'),
        ('took 1m09s', '1m09s'),
        (
            'id 123e4567-e89b-12d3-a456-426614174000',
            '123e4567-e89b-12d3-a456-426614174000',
        ),
        ('commit d7c3e68', 'd7c3e68'),
        ('ship v1.2 soon', 'v1.2'),
        ('a P1 bug', 'P1'),
    )
    for text, match in cases:
      with self.subTest(text=text):
        found = [m.group(0) for p in patterns for m in p.finditer(text)]
        self.assertIn(match, found)

  def test_base_harper_mask_patterns_leave_prose_words(self):
    patterns = test_support.base_config().harper_mask_patterns
    for text in (
        'deface the facade',
        'a decade ago',
        'foo/go/bar and file.go/bar',
        'e.g. the end.',
        'Acme3 tools',
    ):
      with self.subTest(text=text):
        self.assertEqual(
            [m.group(0) for p in patterns for m in p.finditer(text)], []
        )

  def test_harper_config_validation_rejects_invalid_fields(self):
    base = test_support.load_base_data()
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


class ProfileAndOverlayRegistrationTest(unittest.TestCase):

  def test_all_base_profiles_compile_and_expose_expected_settings(self):
    compiled = test_support.base_config()
    self.assertEqual(frozenset(compiled.profiles), models.SUPPORTED_PROFILES)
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
    review_limits = compiled.profiles['review'].short_prose_limits
    self.assertTrue(review_limits.enabled)
    self.assertIsNone(review_limits.warn_words)
    self.assertIsNone(review_limits.error_words)
    self.assertIsNone(review_limits.warn_sentences)
    self.assertIsNone(review_limits.error_sentences)
    self.assertEqual(review_limits.warn_words_per_sentence, 32)
    self.assertEqual(review_limits.error_words_per_sentence, 50)
    self.assertTrue(review_limits.warn_bare_urls)
    for profile in (
        'human-doc',
        'bug',
        'cl-desc',
        'non-technical',
        'chat',
        'agent-spec',
        'notes',
    ):
      with self.subTest(short_prose_disabled=profile):
        self.assertFalse(compiled.profiles[profile].short_prose_limits.enabled)

  def test_exclude_profiles_applies_to_overlay_profiles_and_honors_overrides(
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
    compiled = test_support.compile_test_config(overlay_data)
    res = test_support.lint_structural(
        'Returned `HTTP 503` at `P99` for `12%` of traffic.\n',
        profile='custom-docs',
        config=compiled,
    )
    flagged = [finding.match for finding in _by_rule(res, 'backticked-prose')]
    self.assertEqual(flagged, ['HTTP 503', 'P99', '12%'])

    for_agents_leak = '## For agents\n\nSee INTERNAL_SPEC.\n'
    res_overridden = test_support.lint_structural(
        for_agents_leak, profile='human-doc', config=compiled
    )
    self.assertNotIn('scoped-leak', _rules(res_overridden))

    res_remaining = test_support.lint_structural(
        for_agents_leak, profile='custom-docs', config=compiled
    )
    self.assertIn('scoped-leak', _rules(res_remaining))

    for excluded in ('agent-spec', 'notes'):
      with self.subTest(excluded_profile=excluded):
        res_excluded = test_support.lint_structural(
            for_agents_leak, profile=excluded, config=compiled
        )
        self.assertNotIn('scoped-leak', _rules(res_excluded))

  def test_exclude_profiles_rejects_conflict_and_unknown_profile(self):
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
      test_support.compile_test_config(bad_overlay)

    bad_exclude: dict[str, object] = {
        'backticked_prose_patterns': [{
            'pattern': 'foo',
            'exclude_profiles': ['no-such-profile'],
        }]
    }
    with self.assertRaisesRegex(ValueError, 'Unknown profile'):
      test_support.compile_test_config(bad_exclude)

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
    shortlinks = no_bug_config.shortlink_collisions
    self.assertIsNotNone(shortlinks)
    self.assertEqual(shortlinks.profiles, frozenset())

  def test_dynamic_overlay_profile_compiles_and_lints_document(self):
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
    compiled = test_support.compile_test_config(overlay_data)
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
      engine.lint_document(
          masked_doc, test_support.base_config(), profile='custom-docs'
      )

    res = test_support.lint_structural(
        'Contains SECRET_TOKEN here.\n',
        profile='custom-docs',
        config=compiled,
    )
    self.assertFalse(res.ok)
    self.assertEqual(_rules(res), ['custom-secret'])

  def test_dynamic_overlay_profile_cli_accepts_registered_and_rejects_missing(
      self,
  ):
    overlay_data: dict[str, object] = {
        'profiles': {
            'custom-docs': {
                'nested_list': {'enabled': True, 'max_depth': 2},
                'footnote_integrity': {'enabled': True, 'ban_all': False},
            }
        },
    }
    with tempfile.TemporaryDirectory() as tmp_dir:
      overlay_dir = os.path.join(tmp_dir, 'overlay')
      empty_dir = os.path.join(tmp_dir, 'empty')
      os.makedirs(overlay_dir)
      os.makedirs(empty_dir)
      with open(
          os.path.join(overlay_dir, 'overlay.json'), 'w', encoding='utf-8'
      ) as overlay_file:
        json.dump(overlay_data, overlay_file)
      sample = os.path.join(tmp_dir, 'doc.md')
      with open(sample, 'w', encoding='utf-8') as sample_file:
        sample_file.write('Clean document.\n')

      ok_outcome = test_support.run_cli([
          '--profile=custom-docs',
          '--no-vale',
          '--no-harper',
          f'--overlay={overlay_dir}',
          sample,
      ])
      self.assertEqual(ok_outcome.returncode, 0, msg=ok_outcome.stderr)

      missing_outcome = test_support.run_cli([
          '--profile=custom-docs',
          '--no-vale',
          '--no-harper',
          f'--overlay={empty_dir}',
          sample,
      ])
      self.assertEqual(missing_outcome.returncode, 2)
      self.assertIn('Unknown profile', missing_outcome.stderr)
      self.assertIn('custom-docs', missing_outcome.stderr)

  def test_profile_extends_single_and_multi_hop_inheritance_without_mutation(
      self,
  ):
    raw_config: dict[str, object] = {
        'profiles': {
            # Declared before its parent to verify order-independent resolution.
            'grandchild': {
                'extends': 'child',
                'nested_list': {'max_depth': 1},
                'disabled_rules': ['EM-DASH', 'typography'],
                'vale_disabled_rules': ['cashpw.Slop'],
            },
            'child': {
                'extends': 'root',
                'backtick_density': {'min_words': 15},
                'disabled_rules': ['em-dash'],
                'harper_disabled_rules': ['LongSentences'],
            },
            'root': {
                'backtick_density': {
                    'enabled': True,
                    'min_words': 20,
                    'warn_per_100w': 1.5,
                },
                'nested_list': {'enabled': True, 'max_depth': 3},
                'footnote_integrity': {'enabled': True, 'ban_all': False},
                'vale_disabled_rules': ['cashpw.Headings'],
                'harper_disabled_rules': ['OxfordComma'],
            },
        }
    }
    snapshot = copy.deepcopy(raw_config)
    compiled = config.parse_config(raw_config)

    # Source input dicts must not be mutated during resolution.
    self.assertEqual(raw_config, snapshot)

    root = compiled.profiles['root']
    child = compiled.profiles['child']
    grandchild = compiled.profiles['grandchild']

    self.assertEqual(root.backtick_density.min_words, 20)
    self.assertEqual(root.nested_list.max_depth, 3)
    self.assertEqual(root.disabled_rules, ())
    self.assertEqual(root.vale_disabled_rules, ('cashpw.Headings',))
    self.assertEqual(root.harper_disabled_rules, ('OxfordComma',))

    self.assertTrue(child.backtick_density.enabled)
    self.assertEqual(child.backtick_density.min_words, 15)
    self.assertEqual(child.backtick_density.warn_per_100w, 1.5)
    self.assertTrue(child.nested_list.enabled)
    self.assertEqual(child.nested_list.max_depth, 3)
    self.assertEqual(child.disabled_rules, ('em-dash',))
    self.assertEqual(
        child.harper_disabled_rules, ('OxfordComma', 'LongSentences')
    )

    self.assertTrue(grandchild.backtick_density.enabled)
    self.assertEqual(grandchild.backtick_density.min_words, 15)
    self.assertTrue(grandchild.nested_list.enabled)
    self.assertEqual(grandchild.nested_list.max_depth, 1)
    self.assertIs(
        grandchild.footnote_integrity.mode, models.FootnoteMode.VALIDATE
    )
    self.assertEqual(grandchild.disabled_rules, ('em-dash', 'typography'))
    self.assertEqual(
        grandchild.vale_disabled_rules, ('cashpw.Headings', 'cashpw.Slop')
    )
    self.assertEqual(
        grandchild.harper_disabled_rules, ('OxfordComma', 'LongSentences')
    )

  def test_profile_extends_overlay_extending_and_overriding_base_profiles(self):
    overlay: dict[str, object] = {
        'profiles': {
            'human-doc': {'vale_disabled_rules': ['work.Extra']},
            'team-doc': {'extends': 'human-doc'},
            'team-doc-tight': {
                'extends': 'team-doc',
                'nested_list': {'max_depth': 1},
                'disabled_rules': ['typography'],
            },
            'notes': {'extends': 'human-doc'},
        }
    }
    compiled = test_support.compile_test_config(overlay)

    self.assertEqual(
        compiled.profiles['team-doc'], compiled.profiles['human-doc']
    )
    self.assertEqual(
        compiled.profiles['team-doc'].vale_disabled_rules, ('work.Extra',)
    )
    self.assertEqual(
        compiled.profiles['team-doc-tight'].nested_list.max_depth, 1
    )
    self.assertTrue(
        compiled.profiles['team-doc-tight'].backtick_density.enabled
    )
    self.assertEqual(
        compiled.profiles['team-doc-tight'].disabled_rules, ('typography',)
    )
    # Base profile `notes` keeps its own keys overriding inherited `human-doc`
    # while inheriting `human-doc`'s merged `vale_disabled_rules`.
    self.assertFalse(compiled.profiles['notes'].backtick_density.enabled)
    self.assertEqual(
        compiled.profiles['notes'].vale_disabled_rules,
        ('work.Extra', 'cashpw.Headings'),
    )

  def test_profile_extends_rejects_invalid_values_unknown_parent_and_cycles(
      self,
  ):
    base = test_support.load_base_data()
    for bad_extends in (
        None,
        '',
        '   ',
        ' human-doc ',
        123,
        True,
        ['human-doc'],
        {},
    ):
      with self.subTest(bad_extends=bad_extends):
        with self.assertRaisesRegex(ValueError, 'invalid "extends"'):
          config.parse_config(
              base, {'profiles': {'custom': {'extends': bad_extends}}}
          )

    with self.assertRaisesRegex(
        ValueError, "Profile 'custom' extends unknown profile 'missing'"
    ):
      config.parse_config(
          base, {'profiles': {'custom': {'extends': 'missing'}}}
      )

    cycle_cases: tuple[tuple[str, dict[str, object], str], ...] = (
        (
            'self_cycle',
            {'profiles': {'alpha': {'extends': 'alpha'}}},
            'cycle detected: alpha -> alpha',
        ),
        (
            'two_hop_cycle',
            {
                'profiles': {
                    'alpha': {'extends': 'beta'},
                    'beta': {'extends': 'alpha'},
                }
            },
            'cycle detected: alpha -> beta -> alpha',
        ),
        (
            'multi_hop_cycle_with_tail',
            {
                'profiles': {
                    'entry': {'extends': 'alpha'},
                    'alpha': {'extends': 'beta'},
                    'beta': {'extends': 'gamma'},
                    'gamma': {'extends': 'alpha'},
                }
            },
            'cycle detected: alpha -> beta -> gamma -> alpha',
        ),
    )
    for case_name, raw_data, expected_pattern in cycle_cases:
      with self.subTest(case=case_name):
        with self.assertRaisesRegex(ValueError, expected_pattern):
          config.parse_config(raw_data)

  def test_profile_disabled_rules_parsing_dedup_and_validation(self):
    base_compiled = test_support.base_config()
    for profile_name in models.SUPPORTED_PROFILES:
      self.assertEqual(base_compiled.profiles[profile_name].disabled_rules, ())

    compiled = test_support.compile_test_config({
        'profiles': {
            'human-doc': {
                'disabled_rules': [
                    'em-dash',
                    'EM-DASH',
                    'cashpw.Slop',
                    'cashpw.slop',
                    'harper.LongSentences',
                    'typography',
                ]
            }
        }
    })
    self.assertEqual(
        compiled.profiles['human-doc'].disabled_rules,
        ('em-dash', 'cashpw.Slop', 'harper.LongSentences', 'typography'),
    )

    base = test_support.load_base_data()
    for bad_rules in (
        'em-dash',
        123,
        [''],
        ['   '],
        [' em-dash '],
        ['em dash'],
        ['em\tdash'],
        ['em-dash,typography'],
        ['-em-dash'],
        [42],
        [None],
    ):
      with self.subTest(bad_rules=bad_rules):
        with self.assertRaisesRegex(ValueError, 'disabled_rules'):
          config.parse_config(
              base, {'profiles': {'human-doc': {'disabled_rules': bad_rules}}}
          )

  def test_profile_disabled_rules_split_into_backend_lists_at_parse_time(
      self,
  ):
    compiled = config.parse_config({
        'profiles': {
            'doc': {
                'vale_disabled_rules': ['cashpw.Headings'],
                'harper_disabled_rules': ['OxfordComma'],
                'disabled_rules': [
                    'em-dash',
                    'cashpw.Slop',
                    'CASHPW.HEADINGS',
                    'HARPER.LongSentences',
                    'harper.oxfordcomma',
                ],
            }
        }
    })
    doc = compiled.profiles['doc']
    self.assertEqual(
        doc.disabled_rules,
        (
            'em-dash',
            'cashpw.Slop',
            'CASHPW.HEADINGS',
            'HARPER.LongSentences',
            'harper.oxfordcomma',
        ),
    )
    self.assertEqual(
        doc.vale_disabled_rules, ('cashpw.Headings', 'cashpw.Slop')
    )
    self.assertEqual(
        doc.harper_disabled_rules, ('OxfordComma', 'LongSentences')
    )

    base = test_support.load_base_data()
    for field_name, bad_rules in (
        ('disabled_rules', ['harper.']),
        ('disabled_rules', ['HARPER.']),
        # Harper lists reject surrounding whitespace like `disabled_rules`.
        ('harper_disabled_rules', [' OxfordComma']),
        ('harper_disabled_rules', ['OxfordComma ']),
    ):
      with self.subTest(field_name=field_name, bad_rules=bad_rules):
        with self.assertRaisesRegex(ValueError, field_name):
          config.parse_config(
              base, {'profiles': {'human-doc': {field_name: bad_rules}}}
          )

  def test_merge_and_split_rule_names(self):
    self.assertEqual(
        config.merge_rule_names(['a', 'B'], ('b', 'C'), iter(['A', 'd'])),
        ('a', 'B', 'C', 'd'),
    )
    self.assertEqual(config.merge_rule_names(), ())
    self.assertEqual(
        config.split_backend_rule_names((
            'em-dash',
            'cashpw.Slop',
            'Harper.LongSentences',
            'harper.longsentences',
            'CASHPW.SLOP',
        )),
        (('cashpw.Slop',), ('LongSentences',)),
    )

  def test_footnote_integrity_merges_across_mode_and_legacy_keys(self):
    cases: tuple[tuple[str, dict[str, object], dict[str, object], str], ...] = (
        (
            'legacy_disable_over_legacy_ban_all',
            {'enabled': True, 'ban_all': True},
            {'enabled': False},
            'disabled',
        ),
        (
            'legacy_disable_over_mode_ban_all',
            {'mode': 'ban_all'},
            {'enabled': False},
            'disabled',
        ),
        (
            'legacy_unban_over_mode_ban_all',
            {'mode': 'ban_all'},
            {'ban_all': False},
            'validate',
        ),
        (
            'legacy_ban_all_over_disabled',
            {'enabled': False},
            {'ban_all': True},
            'ban_all',
        ),
        (
            'legacy_enable_over_mode_disabled',
            {'mode': 'disabled'},
            {'enabled': True},
            'validate',
        ),
        (
            'legacy_enable_keeps_inherited_ban_all',
            {'enabled': True, 'ban_all': True},
            {'enabled': True},
            'ban_all',
        ),
        (
            'mode_over_legacy',
            {'enabled': True, 'ban_all': True},
            {'mode': 'validate'},
            'validate',
        ),
    )
    for case_name, parent, child, expected in cases:
      with self.subTest(case=case_name, path='extends'):
        compiled = config.parse_config({
            'profiles': {
                'root': {'footnote_integrity': parent},
                'child': {'extends': 'root', 'footnote_integrity': child},
            }
        })
        self.assertIs(
            compiled.profiles['child'].footnote_integrity.mode,
            models.FootnoteMode(expected),
        )
      with self.subTest(case=case_name, path='overlay'):
        compiled = config.parse_config(
            {'profiles': {'root': {'footnote_integrity': parent}}},
            {'profiles': {'root': {'footnote_integrity': child}}},
        )
        self.assertIs(
            compiled.profiles['root'].footnote_integrity.mode,
            models.FootnoteMode(expected),
        )

    # A child that sets contradictory legacy keys itself still fails loudly.
    with self.assertRaisesRegex(ValueError, 'conflicts with ban_all=True'):
      config.parse_config({
          'profiles': {
              'root': {'footnote_integrity': {'mode': 'validate'}},
              'child': {
                  'extends': 'root',
                  'footnote_integrity': {'enabled': False, 'ban_all': True},
              },
          }
      })

  def test_profile_extends_inherits_rule_level_profile_targeting(self):
    compiled = config.parse_config({
        'profiles': {
            'bug': {},
            'bug-child': {'extends': 'bug'},
            'doc': {},
            'doc-child': {'extends': 'doc'},
            'doc-grandchild': {'extends': 'doc-child'},
            'doc-excluded-child': {'extends': 'doc'},
            'notes': {},
            'notes-child': {'extends': 'notes'},
        },
        'shortlink_collision_prefixes': ['go'],
        'dismissive_triage_patterns': [{'pattern': 'trivial'}],
        'backticked_prose_patterns': [
            {'pattern': 'prod', 'exclude_profiles': ['notes']}
        ],
        'safety_patterns': [
            {'rule': 'include-rule', 'pattern': 'x', 'profiles': ['doc']},
            {
                'rule': 'override-rule',
                'pattern': 'z',
                'exclude_profiles': ['notes', 'doc-excluded-child'],
                'profile_overrides': {
                    'doc': {'scope': 'prose'},
                    'doc-child': {'scope': 'above_details'},
                },
            },
        ],
    })
    all_profiles = frozenset(compiled.profiles)
    doc_family = frozenset(
        {'doc', 'doc-child', 'doc-grandchild', 'doc-excluded-child'}
    )

    self.assertIsNotNone(compiled.shortlink_collisions)
    self.assertEqual(
        compiled.shortlink_collisions.profiles, {'bug', 'bug-child'}
    )
    (dismissive,) = compiled.dismissive_triage_patterns
    self.assertEqual(dismissive.profiles, {'bug', 'bug-child'})
    (backtick,) = compiled.backticked_prose_patterns
    self.assertEqual(backtick.profiles, all_profiles - {'notes', 'notes-child'})
    include_rules = [
        rule for rule in compiled.safety_patterns if rule.rule == 'include-rule'
    ]
    self.assertEqual(len(include_rules), 1)
    self.assertEqual(include_rules[0].profiles, doc_family)

    override_rules = [
        rule
        for rule in compiled.safety_patterns
        if rule.rule == 'override-rule'
    ]
    scope_by_profile: dict[str, models.PatternScope | None] = {}
    for profile_name in sorted(all_profiles):
      active = [
          rule
          for rule in override_rules
          if rule.profiles is None or profile_name in rule.profiles
      ]
      self.assertLessEqual(len(active), 1, msg=profile_name)
      scope_by_profile[profile_name] = active[0].scope if active else None
    self.assertEqual(
        scope_by_profile,
        {
            'bug': models.PatternScope.RAW,
            'bug-child': models.PatternScope.RAW,
            'doc': models.PatternScope.PROSE,
            # An explicit child override wins over the parent override.
            'doc-child': models.PatternScope.ABOVE_DETAILS,
            # The nearest ancestor override wins.
            'doc-grandchild': models.PatternScope.ABOVE_DETAILS,
            # An explicit child exclusion wins over the parent override.
            'doc-excluded-child': None,
            'notes': None,
            'notes-child': None,
        },
    )


class GlossaryAndDisableParsingTest(unittest.TestCase):

  def test_disable_invalid_empty_raises_value_error(self):
    for bad in (('',), (' , ',)):
      with self.subTest(bad=bad):
        with self.assertRaisesRegex(ValueError, '--disable'):
          config.parse_disabled_rules(bad)

  def test_load_glossary_terms_merges_files_inline_and_validates_paths(self):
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

      for missing_path in (
          os.path.join(tmp_dir, 'missing.txt'),
          os.path.join(tmp_dir, 'missing.glossary'),
          os.path.join(tmp_dir, 'sub', 'terms'),
      ):
        with self.subTest(missing_path=missing_path):
          with self.assertRaisesRegex(
              FileNotFoundError, 'Glossary file not found'
          ):
            config.load_glossary_terms((missing_path,), use_user_glossary=False)

      with self.assertRaisesRegex(ValueError, 'Glossary path is a directory'):
        config.load_glossary_terms((tmp_dir,), use_user_glossary=False)
      for empty_arg in (('',), (' , ',)):
        with self.subTest(empty_arg=empty_arg):
          with self.assertRaisesRegex(ValueError, '--glossary'):
            config.load_glossary_terms(empty_arg, use_user_glossary=False)

  def test_load_glossary_terms_treats_bare_cwd_dirname_as_inline_term(self):
    # Bare inline terms matching a CWD directory name stay inline terms,
    # while explicit path-shaped directories still raise ValueError.
    with tempfile.TemporaryDirectory() as tmp_dir:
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

  def test_resolve_user_glossary_path_env_default_and_safety_only_skip(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      user_file = os.path.join(tmp_dir, 'user.txt')
      with open(user_file, 'w', encoding='utf-8') as file_obj:
        file_obj.write('Pathfinder\nLAP\n')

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


class BackendBinaryResolutionTest(unittest.TestCase):

  def setUp(self):
    super().setUp()
    tmp_dir = tempfile.TemporaryDirectory()
    self.addCleanup(tmp_dir.cleanup)
    self._home_dir = os.path.join(tmp_dir.name, 'home')
    self._local_bin = os.path.join(self._home_dir, '.local', 'bin')
    self._path_dir = os.path.join(tmp_dir.name, 'path_bin')
    os.makedirs(self._local_bin)
    os.makedirs(self._path_dir)
    self._explicit_bin = test_support.make_exec_stub(
        tmp_dir.name, 'explicit-tool'
    )
    self._env_bin = test_support.make_exec_stub(self._home_dir, 'env-tool')
    self._non_exec = os.path.join(tmp_dir.name, 'not-exec')
    with open(self._non_exec, 'w', encoding='utf-8') as file_obj:
      file_obj.write('not executable\n')
    env_patcher = mock.patch.dict(
        os.environ, {'HOME': self._home_dir, 'PATH': self._path_dir}, clear=True
    )
    env_patcher.start()
    self.addCleanup(env_patcher.stop)

  def _resolve_tool(
      self,
      bin_override: str | None = None,
      fallback_names: tuple[str, ...] = ('alt-tool',),
  ) -> str | None:
    return config.resolve_backend_binary(
        bin_override,
        env_var='TEST_TOOL_BIN',
        default_name='tool',
        fallback_names=fallback_names,
    )

  def test_explicit_arg_takes_precedence_and_never_falls_back(self):
    test_support.make_exec_stub(self._path_dir, 'alt-tool')
    self.assertEqual(self._resolve_tool(self._explicit_bin), self._explicit_bin)
    self.assertIsNone(self._resolve_tool(self._non_exec))

  def test_env_var_expands_home_and_never_falls_back_when_invalid(self):
    test_support.make_exec_stub(self._path_dir, 'alt-tool')
    os.environ['TEST_TOOL_BIN'] = ' ~/env-tool '
    self.assertEqual(self._resolve_tool(), self._env_bin)
    os.environ['TEST_TOOL_BIN'] = self._non_exec
    self.assertIsNone(self._resolve_tool())

  def test_blank_env_var_falls_through_to_path_and_local_bin_fallbacks(self):
    fallback_path_bin = test_support.make_exec_stub(self._path_dir, 'alt-tool')
    fallback_local_bin = test_support.make_exec_stub(
        self._local_bin, 'local-tool'
    )
    os.environ['TEST_TOOL_BIN'] = '   '
    self.assertEqual(
        self._resolve_tool(fallback_names=('alt-tool', 'local-tool')),
        fallback_path_bin,
    )
    self.assertEqual(
        self._resolve_tool(fallback_names=('missing', 'local-tool')),
        fallback_local_bin,
    )

  def test_default_name_lookup_order_beats_fallback_names(self):
    # ~/.local/bin/<default> beats a fallback on PATH, and PATH/<default>
    # beats ~/.local/bin/<default>.
    test_support.make_exec_stub(self._path_dir, 'alt-tool')
    os.environ['TEST_TOOL_BIN'] = '   '
    local_tool = test_support.make_exec_stub(self._local_bin, 'tool')
    self.assertEqual(self._resolve_tool(), local_tool)
    path_tool = test_support.make_exec_stub(self._path_dir, 'tool')
    self.assertEqual(self._resolve_tool(), path_tool)

  def test_vale_and_harper_wrappers_bind_own_env_vars_and_names(self):
    vale_path = test_support.make_exec_stub(self._path_dir, 'vale')
    harper_path = test_support.make_exec_stub(self._local_bin, 'harper-cli')
    self.assertEqual(vale.resolve_vale_binary(), vale_path)
    self.assertEqual(harper.resolve_harper_binary(), harper_path)
    os.environ['LINT_PROSE_VALE_BIN'] = ' ~/env-tool '
    os.environ['LINT_PROSE_HARPER_BIN'] = ' ~/env-tool '
    self.assertEqual(vale.resolve_vale_binary(), self._env_bin)
    self.assertEqual(harper.resolve_harper_binary(), self._env_bin)

  def test_describe_rejected_binary_override_formats_arg_and_env_errors(self):
    with tempfile.TemporaryDirectory() as tmp_dir:
      home_dir = os.path.join(tmp_dir, 'home')
      os.makedirs(home_dir)
      env_bin = test_support.make_exec_stub(home_dir, 'env-bin')
      non_exec = os.path.join(tmp_dir, 'not-exec')
      with open(non_exec, 'w', encoding='utf-8') as file_obj:
        file_obj.write('not executable\n')

      with mock.patch.dict(os.environ, {'HOME': home_dir}, clear=True):
        self.assertEqual(
            config.describe_rejected_binary_override(
                non_exec, arg_name='tool_bin', env_var='TEST_TOOL_BIN'
            ),
            f'tool_bin={non_exec} is not an executable file',
        )
        self.assertEqual(
            harper.describe_rejected_harper_override(non_exec),
            f'harper_bin={non_exec} is not an executable file',
        )
        self.assertEqual(
            harper.describe_rejected_harper_override(''),
            "harper_bin='' is not an executable file",
        )
        self.assertEqual(
            vale.describe_rejected_vale_override(''),
            "vale_bin='' is not an executable file",
        )

        os.environ['LINT_PROSE_HARPER_BIN'] = ' ~/env-bin '
        self.assertEqual(harper.describe_rejected_harper_override(), '')
        self.assertEqual(
            config.describe_rejected_binary_override(
                env_bin, arg_name='tool_bin', env_var='TEST_TOOL_BIN'
            ),
            '',
        )

        os.environ['LINT_PROSE_HARPER_BIN'] = non_exec
        self.assertEqual(
            harper.describe_rejected_harper_override(),
            f'LINT_PROSE_HARPER_BIN={non_exec} is not an executable file',
        )
        os.environ['LINT_PROSE_VALE_BIN'] = non_exec
        self.assertEqual(
            vale.describe_rejected_vale_override(),
            f'LINT_PROSE_VALE_BIN={non_exec} is not an executable file',
        )


if __name__ == '__main__':
  unittest.main()
