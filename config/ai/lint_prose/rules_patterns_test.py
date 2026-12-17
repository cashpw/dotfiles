"""Pure-stdlib tests for safety patterns, profiles, acronyms, and CL rules."""

import json
import os
import tempfile
import unittest

from . import config
from . import engine
from . import lint_prose
from . import models
from . import rules_acronyms
from . import rules_cl
from . import rules_patterns
from . import test_support


def _rules(result: models.LintResult) -> list[str]:
  return [finding.rule for finding in result.findings]


def _by_rule(result: models.LintResult, rule: str) -> list[models.Finding]:
  return [finding for finding in result.findings if finding.rule == rule]


class SafetyAndPatternRulesTest(unittest.TestCase):

  def test_backticked_prose_flags_plain_tokens(self):
    bad = 'Returned `HTTP 403` at `P95` affecting `12.5%` of traffic.\n'
    result = test_support.lint_structural(bad)
    matches = [
        finding.match for finding in _by_rule(result, 'backticked-prose')
    ]
    self.assertEqual(matches, ['HTTP 403', 'P95', '12.5%'])

  def test_backticked_prose_allows_flags_and_code_identifiers(self):
    clean = (
        'Flags `--status=403` and `HTTP_403` and `0` and `` `HTTP 403` `` '
        'stay clean.\n'
    )
    result = test_support.lint_structural(clean)
    self.assertEqual(_by_rule(result, 'backticked-prose'), [])

  def test_base_safety_patterns_full_mode(self):
    doc = (
        'Certainly! Here is the answer.\n\n'
        'See [ref](https://example.org/?utm_source=chatgpt.com) and '
        'oaicite:1 plus <span class="sidenote">note</span>.\n\n'
        'I hope this helps. Let me know if you have any more questions.\n'
        'Let me know if Friday works for our sync.\n'
    )
    full = test_support.lint_structural(doc)
    self.assertIn('ai-citation-leak', _rules(full))
    self.assertIn('ai-url-leak', _rules(full))
    self.assertIn('tufte-html-leak', _rules(full))
    self.assertIn('chatbot-residue', _rules(full))
    self.assertIn('chatbot-opener', _rules(full))
    self.assertEqual(len(_by_rule(full, 'chatbot-residue')), 2)

  def test_safety_only_mode_filters_to_non_overridable_only(self):
    doc = 'Certainly! Here is the answer.\n\nI hope this helps.\n'
    # Leave default use_vale/use_harper enabled to verify safety_only skips
    # them.
    safety = lint_prose.lint_text(
        doc,
        safety_only=True,
        config=test_support.base_config(),
        use_user_glossary=False,
    )
    self.assertEqual(safety.backends, ('structural',))
    self.assertEqual(dict(safety.skipped_backends), {})
    self.assertEqual(_rules(safety), ['chatbot-residue'])
    self.assertTrue(safety.findings[0].non_overridable)

  def test_overlay_shortlinks_dismissive_triage_and_channel_fences(self):
    compiled = test_support.synthetic_overlay_config()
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
    result = test_support.lint_structural(
        bug_doc, profile='bug', config=compiled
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

    above_fold = test_support.lint_structural(
        'See [spec](https://example.org/internal-spec.md).\n',
        profile='bug',
        safety_only=True,
        config=compiled,
    )
    self.assertIn('internal-spec-leak', _rules(above_fold))

  def test_shortlink_collisions_empty_or_null_profiles_disable_rule(self):
    base = test_support.load_base_data()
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
        self.assertIsNotNone(shortlinks)
        self.assertEqual(shortlinks.profiles, frozenset())
        for profile in ('bug', 'human-doc', 'cl-desc'):
          result = test_support.lint_structural(
              'See docs/pkg/server.py in text.\n',
              profile=profile,
              config=compiled,
          )
          self.assertEqual(_by_rule(result, 'shortlink-collisions'), [])

  def test_non_for_agents_scope_allows_for_agents_and_resumes_after_sibling(
      self,
  ):
    doc = (
        '# Guide\n\n'
        'Plain summary.\n\n'
        '## For agents\n\n'
        'See https://example.org/internal-spec.md for details.\n\n'
        '## Next section\n\n'
        'Leaked https://example.org/internal-spec.md outside agents.\n'
    )
    result = test_support.lint_structural(
        doc,
        profile='human-doc',
        config=test_support.synthetic_overlay_config(),
    )
    leaks = _by_rule(result, 'internal-spec-leak')
    self.assertEqual(
        [(finding.line, finding.rule) for finding in leaks],
        [(11, 'internal-spec-leak')],
        msg=test_support.format_findings(leaks),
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
    result = test_support.lint_structural(doc_text)
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(3, 'em-dash'), (8, 'em-dash')],
        msg=test_support.format_findings(result.findings),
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
    structural = engine.lint_document(
        doc, test_support.base_config(), profile='human-doc'
    )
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

  def test_rules_patterns_direct_exports(self):
    doc = lint_prose.mask_markdown('Clean prose.\n')
    self.assertEqual(
        rules_patterns.build_scoped_text(doc, models.PatternScope.PROSE),
        'Clean prose.',
    )
    subject_findings = rules_cl.check_cl_subject(doc, 72)
    self.assertEqual(
        [
            (
                finding.file,
                finding.line,
                finding.col,
                finding.rule,
                finding.severity,
                finding.backend,
                finding.match,
            )
            for finding in subject_findings
        ],
        [('<stdin>', 1, 12, 'cl-hygiene', 'error', 'structural', '.')],
        msg=test_support.format_findings(subject_findings),
    )
    self.assertIn('trailing period', subject_findings[0].message)
    self.assertIn('line 1', subject_findings[0].fix)


class SurfaceProfileRulesTest(unittest.TestCase):

  def test_non_technical_density_nested_list_footnotes_and_acronyms(self):
    single_token = 'The service returned `DEADLINE_EXCEEDED` once.\n'
    res_single = test_support.lint_structural(
        single_token, filename='sample.md', profile='non-technical'
    )
    self.assertNotIn('backtick-density', _rules(res_single))

    crowded = (
        'The rollout updates `alpha` and `beta` across the fleet for users.\n'
    )
    res_crowded = test_support.lint_structural(
        crowded, filename='sample.md', profile='non-technical'
    )
    self.assertIn('backtick-density', _rules(res_crowded))

    nested = '- Top item\n  - Nested item\n'
    res_nested = test_support.lint_structural(
        nested, filename='sample.md', profile='non-technical'
    )
    self.assertIn('nested-bullet-depth', _rules(res_nested))

    footnote = 'See note[^1].\n\n[^1]: Footnote text.\n'
    res_footnote = test_support.lint_structural(
        footnote, filename='sample.md', profile='non-technical'
    )
    self.assertIn('footnote-integrity', _rules(res_footnote))

    acronym = 'The ZQX metric rose last quarter.\n'
    res_acronym = test_support.lint_structural(
        acronym, filename='sample.md', profile='non-technical'
    )
    self.assertIn('unexpanded-acronym', _rules(res_acronym))

  def test_banned_details_tag_on_chat_review_and_non_technical(self):
    snippet = (
        'Summary.\n\n<details>\n\n<summary>More</summary>\n\n'
        'Body.\n\n</details>\n'
    )
    for profile in ('chat', 'review', 'non-technical'):
      with self.subTest(profile=profile):
        res = test_support.lint_structural(
            snippet, filename='sample.md', profile=profile
        )
        self.assertFalse(res.ok)
        details_findings = _by_rule(res, 'banned-details-tag')
        self.assertTrue(details_findings)
        self.assertTrue(
            all(not finding.non_overridable for finding in details_findings)
        )

        res_safety = test_support.lint_structural(
            snippet, filename='sample.md', profile=profile, safety_only=True
        )
        self.assertNotIn('banned-details-tag', _rules(res_safety))

        res_info = test_support.lint_structural(
            snippet, filename='sample.md', profile=profile, style_as_info=True
        )
        self.assertFalse(res_info.ok)
        info_findings = _by_rule(res_info, 'banned-details-tag')
        self.assertTrue(info_findings)
        self.assertTrue(
            all(finding.severity == 'error' for finding in info_findings)
        )

    for profile in ('bug', 'human-doc', 'agent-spec', 'notes'):
      with self.subTest(allowed_profile=profile):
        res = test_support.lint_structural(
            snippet, filename='sample.md', profile=profile
        )
        self.assertNotIn('banned-details-tag', _rules(res))

    fenced = 'Example:\n\n```html\n<details>\n</details>\n```\n'
    res_fenced = test_support.lint_structural(
        fenced, filename='sample.md', profile='review'
    )
    self.assertNotIn('banned-details-tag', _rules(res_fenced))

    inline_code = 'Please remove the `<details>` wrapper here.\n'
    res_inline = test_support.lint_structural(
        inline_code, filename='sample.md', profile='review'
    )
    self.assertNotIn('banned-details-tag', _rules(res_inline))

  def test_banned_heading_on_chat_and_review(self):
    heading = '## Context\n\nDirect explanation.\n'
    for profile in ('chat', 'review'):
      with self.subTest(profile=profile):
        res_non_strict = test_support.lint_structural(
            heading, filename='sample.md', profile=profile
        )
        self.assertTrue(res_non_strict.ok)
        heading_findings = _by_rule(res_non_strict, 'banned-heading')
        self.assertEqual(len(heading_findings), 1)
        self.assertEqual(heading_findings[0].severity, 'warning')

        res = test_support.lint_structural(
            heading, filename='sample.md', profile=profile, strict=True
        )
        self.assertFalse(res.ok)
        self.assertIn('banned-heading', _rules(res))

    for profile in ('human-doc', 'non-technical', 'agent-spec', 'notes'):
      with self.subTest(allowed_profile=profile):
        res = test_support.lint_structural(
            heading, filename='sample.md', profile=profile
        )
        self.assertNotIn('banned-heading', _rules(res))

    fenced = '```python\n# comment\nx = 1\n```\n'
    res_fenced = test_support.lint_structural(
        fenced, filename='sample.md', profile='chat'
    )
    self.assertNotIn('banned-heading', _rules(res_fenced))

  def test_review_prefix_bans_nit_and_minor_and_bare_done_clean(self):
    res_done = test_support.lint_structural(
        'Done.\n', filename='sample.md', profile='review', strict=True
    )
    self.assertTrue(
        res_done.ok, msg=test_support.format_findings(res_done.findings)
    )
    self.assertEqual(res_done.findings, ())

    for prefix in ('nit:', 'minor:', 'NIT:', '**nit:**', '*minor:*'):
      text = f'{prefix} rename `foo` to `bar` for clarity.\n'
      with self.subTest(prefix=prefix, strict=False):
        res = test_support.lint_structural(
            text, filename='sample.md', profile='review'
        )
        self.assertTrue(res.ok)
        self.assertEqual(_rules(res), ['banned-severity-prefix'])
        self.assertEqual(res.findings[0].severity, 'warning')
      with self.subTest(prefix=prefix, strict=True):
        res_strict = test_support.lint_structural(
            text, filename='sample.md', profile='review', strict=True
        )
        self.assertFalse(res_strict.ok)
        self.assertEqual(_rules(res_strict), ['banned-severity-prefix'])
        self.assertEqual(res_strict.findings[0].severity, 'warning')

    for prefix in ('nit:', 'minor:'):
      with self.subTest(prefix=prefix, profile='notes'):
        res_other = test_support.lint_structural(
            f'{prefix} note to self.\n', filename='sample.md', profile='notes'
        )
        self.assertNotIn('banned-severity-prefix', _rules(res_other))

    res_boundary = test_support.lint_structural(
        'init: sets the default state.\n',
        filename='sample.md',
        profile='review',
        strict=True,
    )
    self.assertNotIn('banned-severity-prefix', _rules(res_boundary))

  def test_backticked_prose_profile_scoping(self):
    snippet = 'Returned `HTTP 503` at `P99` for `12%` of traffic.\n'
    for profile in ('non-technical', 'chat', 'review'):
      with self.subTest(flagged_profile=profile):
        res = test_support.lint_structural(
            snippet, filename='sample.md', profile=profile
        )
        self.assertEqual(len(_by_rule(res, 'backticked-prose')), 3)
    for profile in ('agent-spec', 'notes'):
      with self.subTest(allowed_profile=profile):
        res = test_support.lint_structural(
            snippet, filename='sample.md', profile=profile
        )
        self.assertNotIn('backticked-prose', _rules(res))


class AcronymsRulesTest(unittest.TestCase):

  def test_single_use_and_long_acronyms_flagged_without_upper_cap(self):
    doc = 'We compute LAP and OPENAPI on every route.\n'
    result = test_support.lint_structural(doc)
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
    self.assertEqual(test_support.lint_structural(defined).findings, ())

    wrapped_forward = (
        'Compute Lane Aware\nPolyline (LAP) and Missed Turn Rate\n(MTR). '
        'Reuse LAP and MTR later.\n'
    )
    self.assertEqual(test_support.lint_structural(wrapped_forward).findings, ())

    late = (
        'Line one uses LAP early.\n\n'
        'Line three defines Lane Aware Polyline (LAP).\n'
    )
    result = test_support.lint_structural(late)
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
        res = test_support.lint_structural(snippet)
        self.assertEqual(
            [finding.match for finding in res.findings], [want_match]
        )

  def test_reverse_definition_flagged_with_rewrite_guidance(self):
    doc = (
        'We compute LAP (Lane Aware Polyline) on every route. '
        'Downstream steps reuse LAP without repeating the name.\n'
    )
    result = test_support.lint_structural(doc)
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
        res = test_support.lint_structural(f'Check {snippet} cleanly.\n')
        self.assertEqual(len(res.findings), 1)
        self.assertIn(
            f'please rewrite to "{want_rewrite}"', res.findings[0].message
        )

    # Blank line breaks a reverse parenthetical so it does not cross blocks.
    split_reverse = 'Check LAP (Lane Aware\n\nPolyline) later.\n'
    split_res = test_support.lint_structural(split_reverse)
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
    self.assertEqual(test_support.lint_structural(known_doc).findings, ())

    # Includes digit-free lead-word phrases, unanchored verbs, and rejects.
    unknown_doc = (
        'Check LAP (see section 2), MTR (optional), NSD (not seen directly), '
        'UBR (used by routing), ABC (abacus tool), APPL (Application log), '
        'ANLR (Application ready), ABBZ (Ab Zzz), and '
        'QRS (tracks Query Routing Service) now.\n'
    )
    result = test_support.lint_structural(unknown_doc)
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
    self.assertEqual(test_support.lint_structural(doc).findings, ())

    # Bracketed editorial tags are blanked while prose after `:` stays linted.
    editorial = (
        'Baseline is [NEEDS HUMAN INPUT: measure latency] and '
        '[UNVERIFIED: check via metrics] plus [STRUCTURAL GAP: add cap].\n'
    )
    self.assertEqual(test_support.lint_structural(editorial).findings, ())
    editorial_with_acr = 'Check [NEEDS HUMAN INPUT: measure LAP latency].\n'
    self.assertEqual(
        [
            (finding.match, finding.col)
            for finding in test_support.lint_structural(
                editorial_with_acr
            ).findings
        ],
        [('LAP', editorial_with_acr.index('LAP') + 1)],
    )

    sentence_end = 'We compute LAP. Next sentence stays clean.\n'
    sentence_res = test_support.lint_structural(sentence_end)
    self.assertEqual(
        [finding.match for finding in sentence_res.findings],
        ['LAP'],
    )

    glossary_doc = 'Compute LAP and MTR metrics cleanly.\n'
    self.assertEqual(
        test_support.lint_structural(
            glossary_doc, glossary=('LAP,MTR',)
        ).findings,
        (),
    )

    # Long hyphenated strings without `(ACR)` do not backtrack exponentially.
    hyphenated = 'Check foo' + '--a' * 40 + ' and bar' + '-b' * 40 + '.\n'
    self.assertEqual(test_support.lint_structural(hyphenated).findings, ())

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
      result = test_support.lint_structural(doc, overlay_dir=overlay_dir)
      self.assertEqual([finding.match for finding in result.findings], ['BAR'])
      self.assertIn('used 3 times', result.findings[0].message)

      # Updating accept.txt invalidates the compiled config cache.
      with open(accept_path, 'w', encoding='utf-8') as vocab_file:
        vocab_file.write('ACME\nBAR\n')
      refreshed = test_support.lint_structural(doc, overlay_dir=overlay_dir)
      self.assertEqual(refreshed.findings, ())

      # Corrupt accept.txt does not fail open safety_only checks.
      with open(accept_path, 'wb') as corrupt_file:
        corrupt_file.write(b'\xff\xfe\x00')
      safety_res = test_support.lint_structural(
          'Leak oaicite:77.\n',
          overlay_dir=overlay_dir,
          safety_only=True,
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
    self.assertEqual(
        test_support.lint_structural(bug_doc, profile='bug').findings, ()
    )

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
    human_res = test_support.lint_structural(human_zones, profile='human-doc')
    self.assertEqual(
        [finding.match for finding in human_res.findings], ['LAP', 'MTR']
    )

    bug_above_res = test_support.lint_structural(
        'Uses LAP above fold.\n', profile='bug'
    )
    self.assertEqual(
        [finding.match for finding in bug_above_res.findings],
        ['LAP'],
    )

    cl_doc = 'Update LAP routing\n\nUses LAP directly.\n'
    self.assertEqual(
        test_support.lint_structural(cl_doc, profile='cl-desc').findings, ()
    )

    soft = test_support.lint_structural(
        'Uses LAP once.\n', style_as_info=True, strict=True
    )
    self.assertTrue(soft.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft.findings],
        [('unexpanded-acronym', 'info')],
    )


class ClRulesTest(unittest.TestCase):

  def test_clean_cl_description_with_trailers_and_markdown_tag(self):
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
    result = test_support.lint_structural(
        cl_text,
        profile='cl-desc',
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(
        result.findings, (), msg=test_support.format_findings(result.findings)
    )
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
    result = test_support.lint_structural(bad, profile='cl-desc')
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
    result = test_support.lint_structural(doc, profile='cl-desc')
    nested = [
        finding.line
        for finding in _by_rule(result, 'cl-hygiene')
        if 'Nested bullets' in finding.message
    ]
    self.assertEqual(nested, [3, 4])

  def test_cl_required_footer_emits_stable_rule_id(self):
    # Missing required footer emits the dedicated 'cl-required-footer' rule ID.
    bad_cl = 'Update scheduler\n\nTAG=ok\n\nBody text after tag.\n'
    result = test_support.lint_structural(
        bad_cl,
        profile='cl-desc',
        config=test_support.synthetic_overlay_config(),
    )
    footer_findings = _by_rule(result, 'cl-required-footer')
    self.assertEqual(len(footer_findings), 1)
    self.assertEqual(footer_findings[0].severity, 'error')
    self.assertTrue(footer_findings[0].non_overridable)
    self.assertEqual(footer_findings[0].match, 'TAG=ok')

  def test_cl_required_footer_cannot_be_suppressed_by_inline_directives(self):
    compiled = test_support.synthetic_overlay_config()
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
          result = test_support.lint_structural(
              cl_text,
              profile='cl-desc',
              safety_only=safety_only,
              config=compiled,
          )
          self.assertFalse(result.ok)
          footer_findings = _by_rule(result, 'cl-required-footer')
          self.assertEqual(len(footer_findings), 1)
          self.assertTrue(footer_findings[0].non_overridable)

  def test_cl_required_footer_runs_in_safety_only_without_cl_hygiene(self):
    # safety_only on cl-desc checks required footers without running cl-hygiene.
    bad_cl = 'Fix `code` in subject.\n\n## What?\n\nBody text.\n'
    result = test_support.lint_structural(
        bad_cl,
        profile='cl-desc',
        safety_only=True,
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(_rules(result), ['cl-required-footer'])
    self.assertEqual(_by_rule(result, 'cl-hygiene'), [])

  def test_empty_and_leading_comment_commit_subject_and_require_footers(self):
    compiled = test_support.synthetic_overlay_config()
    empty_commit = '\n# Please enter commit message\nJJ:     M a.py\n'
    empty_result = test_support.lint_structural(
        empty_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        require_footers=False,
        config=compiled,
    )
    self.assertEqual(empty_result.findings, ())

    leading_comment = 'JJ: Draft\nFix bug.\n\nBody text.\n'
    no_footers_result = test_support.lint_structural(
        leading_comment,
        filename='edit.jjdescription',
        profile='cl-desc',
        require_footers=False,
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

    safety_no_footers_result = test_support.lint_structural(
        leading_comment,
        filename='edit.jjdescription',
        profile='cl-desc',
        safety_only=True,
        require_footers=False,
        config=compiled,
    )
    self.assertEqual(safety_no_footers_result.findings, ())

    safety_default_result = test_support.lint_structural(
        leading_comment,
        filename='edit.jjdescription',
        profile='cl-desc',
        safety_only=True,
        config=compiled,
    )
    self.assertEqual(_rules(safety_default_result), ['cl-required-footer'])
    self.assertEqual(safety_default_result.findings[0].line, 4)

  def test_cl_required_footer_line_numbers_with_trailing_and_all_ignored(self):
    compiled = test_support.synthetic_overlay_config()
    trailing_ignored_commit = (
        'Update parser masks\n\n'
        'Body prose ending on line three.\n\n'
        'JJ: This commit contains the following changes:\n'
        '# Please enter commit message\n'
        '# ------------------------ >8 ------------------------\n'
        'diff --git a/a.py b/a.py\n'
    )
    trailing_result = test_support.lint_structural(
        trailing_ignored_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        config=compiled,
    )
    self.assertEqual(_rules(trailing_result), ['cl-required-footer'])
    self.assertEqual(trailing_result.findings[0].line, 3)

    comment_only_commit = '# Please enter commit message\nJJ:     M a.py\n\n'
    comment_only_result = test_support.lint_structural(
        comment_only_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        require_footers=True,
        config=compiled,
    )
    self.assertEqual(_rules(comment_only_result), ['cl-required-footer'])
    self.assertEqual(comment_only_result.findings[0].line, 2)


if __name__ == '__main__':
  unittest.main()
