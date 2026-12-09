"""Unit tests for config/ai/lint_prose/lint_prose.py."""

import io
import json
import os
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

_TESTS_DIR = os.path.dirname(os.path.realpath(__file__))
_DOTFILES_ROOT = os.path.normpath(os.path.join(_TESTS_DIR, '..', '..'))
_LINT_PROSE_DIR = os.path.join(_DOTFILES_ROOT, 'config', 'ai', 'lint_prose')
if _LINT_PROSE_DIR not in sys.path:
  sys.path.insert(0, _LINT_PROSE_DIR)

import lint_prose  # pylint: disable=wrong-import-position


def _rules(result: lint_prose.LintResult) -> list[str]:
  return [f.rule for f in result.findings]


def _by_rule(
    result: lint_prose.LintResult, rule: str
) -> list[lint_prose.Finding]:
  return [f for f in result.findings if f.rule == rule]


class MaskerAndSyntaxTest(unittest.TestCase):
  """Tests zone-aware Markdown masking and tricky CommonMark syntax."""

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
    res = lint_prose.lint_text(doc, use_vale=False)
    self.assertTrue(res.ok)
    self.assertEqual(res.findings, ())

  def test_multi_backtick_span_and_literal_html_comment_in_code(self):
    doc = (
        'Use `` `<!-- keep -->` `` to document comments.\n\n'
        'This em-dash — must still fire because the comment was in code.\n'
    )
    res = lint_prose.lint_text(doc, use_vale=False)
    em_findings = _by_rule(res, 'em-dash')
    self.assertEqual(len(em_findings), 1)
    self.assertEqual(em_findings[0].line, 3)

  def test_escaped_bracket_link_and_balanced_parens_url(self):
    doc = (
        'Read [\\[API\\] Service Notes](https://example.org/wiki/Foo_(bar)) '
        'for context.\n'
    )
    masked = lint_prose._mask_markdown(doc)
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
    res = lint_prose.lint_text(doc, use_vale=False)
    self.assertEqual(res.findings, ())


class BacktickDensityAndProseTest(unittest.TestCase):
  """Tests backtick-density and backticked-prose checks."""

  def test_density_warn_and_error_thresholds(self):
    words = ' '.join(['word'] * 120)
    warn_doc = f'{words} `one` and `two`.\n'
    warn_res = lint_prose.lint_text(warn_doc, use_vale=False)
    bt = _by_rule(warn_res, 'backtick-density')
    self.assertEqual(len(bt), 1)
    self.assertEqual(bt[0].severity, 'warning')
    self.assertTrue(warn_res.ok)

    err_doc = f'{words} `one`, `two`, and `three`.\n'
    err_res = lint_prose.lint_text(err_doc, use_vale=False)
    bt_err = [
        f
        for f in _by_rule(err_res, 'backtick-density')
        if f.severity == 'error'
    ]
    self.assertEqual(len(bt_err), 1)
    self.assertFalse(err_res.ok)

  def test_short_snippet_still_flags_crowded_sentence(self):
    doc = 'Use `alpha`, `beta`, and `gamma` right here.\n'
    res = lint_prose.lint_text(doc, use_vale=False)
    bt = _by_rule(res, 'backtick-density')
    self.assertEqual(len(bt), 1)
    self.assertEqual(bt[0].severity, 'warning')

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
    res = lint_prose.lint_text(doc, use_vale=False)
    self.assertEqual(_by_rule(res, 'backtick-density'), [])

  def test_backticked_prose_base_patterns_and_negatives(self):
    bad = 'Returned `HTTP 403` at `P95` affecting `12.5%` of traffic.\n'
    res = lint_prose.lint_text(bad, use_vale=False)
    bp = _by_rule(res, 'backticked-prose')
    self.assertEqual(len(bp), 3)

    clean = (
        'Flags `--status=403` and `HTTP_403` and `0` and `` `HTTP 403` `` '
        'stay clean.\n'
    )
    res_clean = lint_prose.lint_text(clean, use_vale=False)
    self.assertEqual(_by_rule(res_clean, 'backticked-prose'), [])


class EmDashAndTypographyTest(unittest.TestCase):
  """Tests em-dash and typography checks."""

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
    res = lint_prose.lint_text(doc, use_vale=False)
    em = _by_rule(res, 'em-dash')
    self.assertEqual([(f.line, f.match) for f in em], [
        (18, '\u2014'),
        (19, '---'),
        (20, '---'),
        (20, '---'),
    ])

  def test_typography_bom_invisible_zwj_curly_latex_emoji(self):
    doc = (
        '\ufeff---\n'
        'title: Test\n'
        '---\n\n'
        '## \U0001F680 Rocket Heading\n\n'
        '- \u2705 Check item\n\n'
        '| Status | Note |\n'
        '| --- | --- |\n'
        '| \u2705 | Table emoji allowed |\n\n'
        'Family \U0001F468\u200d\U0001F469\u200d\U0001F467 and '
        'flag \U0001F3F3\ufe0f\u200d\U0001F308 stay clean.\n'
        'Stray zwj a\u200db, zwsp\u200b, nbsp\u00a0, and \u201ccurly\u201d.\n'
        'Shell pid $$ alone is fine, but $$x + y$$ and \\frac{1}{2} fail.\n'
    )
    res = lint_prose.lint_text(doc, use_vale=False)
    typo = _by_rule(res, 'typography')
    errors = [f for f in typo if f.severity == 'error']
    warnings = [f for f in typo if f.severity == 'warning']
    self.assertEqual([f.match for f in warnings], ['\U0001F680', '\u2705'])
    self.assertIn('U+FEFF', [f.match for f in errors])
    self.assertIn('U+200D', [f.match for f in errors])
    self.assertIn('U+200B', [f.match for f in errors])
    self.assertIn('U+00A0', [f.match for f in errors])
    self.assertIn('\u201c', [f.match for f in errors])
    self.assertIn('$$x + y$$', [f.match for f in errors])
    self.assertIn('\\frac', [f.match for f in errors])
    # Only one U+200D error (stray a\u200db, not the emoji sequences).
    self.assertEqual(sum(1 for f in errors if f.match == 'U+200D'), 1)

  def test_multiline_display_math_block_vs_lone_dollars(self):
    doc = (
        'Current shell PID $$ is logged.\n\n'
        '$$\n'
        'a + b = c\n'
        '$$\n'
    )
    res = lint_prose.lint_text(doc, use_vale=False)
    math_errs = _by_rule(res, 'typography')
    self.assertEqual([(f.line, f.match) for f in math_errs], [(3, '$$')])


class BoldColonWallAndFootnotesTest(unittest.TestCase):
  """Tests bold-colon-wall and footnote-integrity checks."""

  def test_bold_colon_wall_rules_and_exemptions(self):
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
    self.assertEqual(
        _by_rule(
            lint_prose.lint_text(clean, use_vale=False), 'bold-colon-wall'
        ),
        [],
    )

    err_wall = (
        '## Findings\n\n'
        '- **One:** First item.\n'
        '- **Two**: Second item.\n'
        '- **Three:** Third item.\n'
        '- **Four:** Fourth item.\n'
    )
    res_err = lint_prose.lint_text(err_wall, use_vale=False)
    bc_err = _by_rule(res_err, 'bold-colon-wall')
    self.assertEqual(len(bc_err), 1)
    self.assertEqual(bc_err[0].severity, 'error')

    warn_wall = (
        '## Findings\n\n'
        '- **One:** First.\n'
        '- **Two:** Second.\n'
        '- Plain third item.\n'
        '- **Four:** Fourth.\n\n'
        '**This entire paragraph is wrapped in bold formatting.**\n'
    )
    res_warn = lint_prose.lint_text(warn_wall, use_vale=False)
    bc_warn = _by_rule(res_warn, 'bold-colon-wall')
    self.assertEqual(len(bc_warn), 2)
    self.assertTrue(all(f.severity == 'warning' for f in bc_warn))

  def test_footnote_integrity_human_doc_and_banned_surfaces(self):
    valid = (
        'First claim[^a] stands alone.\n\n'
        '[^a]: Supported by second note[^b].\n'
        '[^b]: Chain reference counts as used.\n'
        '[linkref]: https://example.com/docs\n'
    )
    res_ok = lint_prose.lint_text(valid, profile='human-doc', use_vale=False)
    self.assertEqual(_by_rule(res_ok, 'footnote-integrity'), [])

    broken = (
        'Repeat[^dup] and again[^dup] plus missing[^undef].\n\n'
        '[^dup]: First def.\n'
        '[^orphan]: Never cited.\n'
    )
    res_bad = lint_prose.lint_text(broken, profile='human-doc', use_vale=False)
    fn = _by_rule(res_bad, 'footnote-integrity')
    self.assertEqual(len(fn), 3)
    self.assertTrue(all(f.severity == 'error' for f in fn))

    for surface in ('bug', 'cl-desc'):
      res_ban = lint_prose.lint_text(
          'Summary with note[^1].\n\n[^1]: Detail.\n',
          profile=surface,
          use_vale=False,
      )
      self.assertGreaterEqual(
          len(_by_rule(res_ban, 'footnote-integrity')), 2, surface
      )


class DetailsLayerAndClHygieneTest(unittest.TestCase):
  """Tests bug details-layer and cl-desc cl-hygiene checks."""

  def test_details_layer_clean_and_violations(self):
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
    res_ok = lint_prose.lint_text(clean, profile='bug', use_vale=False)
    self.assertEqual(_by_rule(res_ok, 'details-layer'), [])

    bad = (
        'Summary mentions `first_token` and `second_token` above fold.\n'
        '<details>\n'
        '<summary>Bad **bold** & `code`</summary>\n'
        'No blank lines.\n'
        '</details>\n'
        'Trailing line without blank.\n'
    )
    res_bad = lint_prose.lint_text(bad, profile='bug', use_vale=False)
    dl = _by_rule(res_bad, 'details-layer')
    messages = '\n'.join(f.message for f in dl)
    self.assertIn('above <details>', messages)
    self.assertIn('<summary> must be plain text', messages)
    self.assertIn('before <details>', messages)
    self.assertIn('after <details>', messages)
    self.assertIn('before </details>', messages)
    self.assertIn('after </details>', messages)

  def test_cl_hygiene_subject_headers_bullets_markdown_and_footers(self):
    clean = (
        'Add bounded retry backoff to worker loop\n\n'
        'Retries now use exponential jitter capped at 30 seconds.\n\n'
        '- Keeps peak queue depth under 500 items\n'
        '- Drops duplicate retries cleanly\n'
    )
    res_ok = lint_prose.lint_text(clean, profile='cl-desc', use_vale=False)
    self.assertEqual(_by_rule(res_ok, 'cl-hygiene'), [])

    bad = (
        'Fix `foo` in worker loop with a very long subject line that '
        'exceeds seventy-two characters.\n\n'
        '## What?\n\n'
        '- Top bullet\n'
        '  - Nested bullet\n\n'
        'See [guide](https://example.org/guide) and `bar`.\n'
    )
    res_bad = lint_prose.lint_text(bad, profile='cl-desc', use_vale=False)
    cl_findings = _by_rule(res_bad, 'cl-hygiene')
    msgs = '\n'.join(f.message for f in cl_findings)
    self.assertIn('without backticks', msgs)
    self.assertIn('trailing period', msgs)
    self.assertIn('72', msgs)
    self.assertIn('What?', msgs)
    self.assertIn('Nested bullets', msgs)
    self.assertIn('MARKDOWN=true', msgs)


class SafetyDirectivesAndOrgTest(unittest.TestCase):
  """Tests safety patterns, inline suppressions, and .org gating."""

  def test_base_safety_rules_and_safety_only_mode(self):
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
    # Normal teammate "Let me know if Friday works" must not trigger.
    residue = _by_rule(full, 'chatbot-residue')
    self.assertEqual(len(residue), 2)

    safety = lint_prose.lint_text(doc, safety_only=True)
    self.assertEqual(safety.backends, ('structural',))
    self.assertEqual(dict(safety.skipped_backends), {})
    self.assertNotIn('chatbot-opener', _rules(safety))
    self.assertTrue(all(f.non_overridable for f in safety.findings))

  def test_keep_and_disable_filter_both_python_and_vale_but_not_safety(self):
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
    res = lint_prose.lint_text(doc, use_vale=True)
    self.assertIn('vale', res.backends)
    # Line 2: em-dash & cashpw.Slop suppressed by <!-- keep -->, safety stays!
    l2 = [f for f in res.findings if f.line == 2]
    self.assertEqual([f.rule for f in l2], ['chatbot-residue'])
    # Line 6: both em-dash and cashpw.Slop explicitly disabled.
    l6 = [f for f in res.findings if f.line == 6]
    self.assertEqual(l6, [])
    # Line 10: vale off suppresses cashpw.Slop, keeps Python em-dash.
    l10 = [f for f in res.findings if f.line == 10]
    self.assertEqual([f.rule for f in l10], ['em-dash'])

  def test_org_file_skips_markdown_structural_checks(self):
    org_doc = (
        '* Heading with *stars* and =verbatim=\n\n'
        '| Col A | Col B |\n'
        '|-------+-------|\n'
        '| 1     | 2     |\n\n'
        '#+BEGIN_SRC python\n'
        'x = "leverage — foo---bar"\n'
        '#+END_SRC\n\n'
        'Prose with https://example.org/?utm_source=openai and leverage.\n'
        'Stray nbsp\u00a0here and Unicode — dash.\n'
    )
    res = lint_prose.lint_text(org_doc, filename='notes.org', use_vale=True)
    self.assertIn('vale', res.backends)
    rules = _rules(res)
    self.assertIn('ai-url-leak', rules)
    self.assertIn('typography', rules)
    self.assertIn('em-dash', rules)
    self.assertIn('cashpw.Slop', rules)
    # Line 8 inside #+BEGIN_SRC must not fire.
    self.assertEqual([f for f in res.findings if f.line == 8], [])


class OverlayAndValeIsolationTest(unittest.TestCase):
  """Tests overlay deep merge, synthetic work rules, and Vale isolation."""

  def _create_synthetic_overlay(self, root: str) -> str:
    overlay = os.path.join(root, 'overlay')
    os.makedirs(os.path.join(overlay, 'vale_styles', 'work'))
    os.makedirs(os.path.join(overlay, 'vale_styles', 'vocab'))

    overlay_json = {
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
                'message': 'Do not link internal-spec.md above fold.',
                'severity': 'error',
                'non_overridable': True,
                'scope': 'above_details',
                'profiles': ['bug'],
            },
            {
                'rule': 'internal-spec-leak',
                'pattern': r'internal-spec\.md',
                'message': 'Keep internal-spec.md under For agents.',
                'severity': 'error',
                'non_overridable': True,
                'scope': 'non_for_agents',
                'profiles': ['human-doc'],
            },
        ],
    }
    with open(
        os.path.join(overlay, 'overlay.json'), 'w', encoding='utf-8'
    ) as f:
      json.dump(overlay_json, f)

    with open(
        os.path.join(overlay, 'vale_styles', 'work', 'CustomBuzz.yml'),
        'w',
        encoding='utf-8',
    ) as f:
      f.write(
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
    ) as f:
      f.write('AcmeTool\n')

    return overlay

  def test_overlay_features_end_to_end(self):
    with tempfile.TemporaryDirectory() as tmp:
      overlay = self._create_synthetic_overlay(tmp)

      # 1. CL description: required footer + trailing blanks + ignored trailer.
      cl_ok = (
          'Update scheduler retry budget\n\n'
          'Caps exponential backoff at 30 seconds.\n\n'
          'TRAILER: src/a -> src/b\n'
          '  # Ignored comment line with indented bullet\n'
          '  - not a nested bullet\n'
          'TAG=ok\n\n\n'
      )
      res_cl = lint_prose.lint_text(
          cl_ok, profile='cl-desc', overlay_dir=overlay, use_vale=True
      )
      self.assertEqual(res_cl.findings, ())
      self.assertTrue(res_cl.ok)

      cl_bad_tag = 'Update scheduler\n\nTAG=ok\n\nBody text after tag.\n'
      res_bad_tag = lint_prose.lint_text(
          cl_bad_tag, profile='cl-desc', overlay_dir=overlay, use_vale=False
      )
      self.assertIn('cl-hygiene', _rules(res_bad_tag))

      # 2. Shortlink collisions: preserve 1-segment, flag 2-segment & ext.
      bug_doc = (
          'See short/my-doc and short/12345 and repo/docs/guide.md.\n'
          'Also see `docs/guide.md` and https://example.org/docs/guide.md.\n'
          'Bad paths: docs/pkg/server.py and docs/guide.md.\n'
          'Also `staging` and `ref/42` vs `--env=staging` and `staging_db`.\n'
          'Non-trivial change, not a trivial bug.\n\n'
          '<details>\n\n'
          '<summary>Agent details</summary>\n\n'
          'Link [spec](https://example.org/internal-spec.md) and trivial.\n\n'
          '</details>\n'
      )
      res_bug = lint_prose.lint_text(
          bug_doc, profile='bug', overlay_dir=overlay, use_vale=False
      )
      collisions = _by_rule(res_bug, 'shortlink-collisions')
      self.assertEqual(
          [f.match for f in collisions], ['docs/pkg/server.py', 'docs/guide.md']
      )
      bt_prose = _by_rule(res_bug, 'backticked-prose')
      self.assertEqual([f.match for f in bt_prose], ['staging', 'ref/42'])
      dismissive = _by_rule(res_bug, 'dismissive-triage')
      self.assertEqual(len(dismissive), 1)
      self.assertEqual(dismissive[0].line, 5)
      # internal-spec.md inside <details> must NOT fire.
      self.assertEqual(_by_rule(res_bug, 'internal-spec-leak'), [])

      # Above <details> internal-spec.md MUST fire even in safety-only.
      bug_leak = 'See [spec](https://example.org/internal-spec.md).\n'
      res_leak = lint_prose.lint_text(
          bug_leak, profile='bug', overlay_dir=overlay, safety_only=True
      )
      self.assertIn('internal-spec-leak', _rules(res_leak))

      # 3. Overlay Vale work style + vocab + non_for_agents scope.
      doc_md = (
          '# Using AcmeTool cleanly\n\n'
          'Avoid synergetic phrasing.\n\n'
          '## For agents\n\n'
          'See https://example.org/internal-spec.md for details.\n'
      )
      res_md = lint_prose.lint_text(
          doc_md, profile='human-doc', overlay_dir=overlay, use_vale=True
      )
      self.assertIn('vale', res_md.backends)
      self.assertIn('work.CustomBuzz', _rules(res_md))
      # AcmeTool accepted by vocab -> no cashpw.Headings warning.
      self.assertEqual(_by_rule(res_md, 'cashpw.Headings'), [])
      # internal-spec.md under For agents -> allowed.
      self.assertEqual(_by_rule(res_md, 'internal-spec-leak'), [])

      # Verify explicit overlay_dir takes precedence over env var.
      other_overlay = os.path.join(tmp, 'empty_overlay')
      os.makedirs(other_overlay)
      with mock.patch.dict(os.environ, {'LINT_PROSE_OVERLAY_DIR': overlay}):
        cfg_env = lint_prose.load_config()
        self.assertIn('TAG=ok', cfg_env['required_final_footer_tags'])
        cfg_explicit = lint_prose.load_config(overlay_dir=other_overlay)
        self.assertEqual(cfg_explicit['required_final_footer_tags'], [])

      # Verify MARKDOWN=true satisfies fenced code and <details> in cl-desc.
      cl_md = (
          'Add cache metrics\n\n'
          '```text\n'
          'hits=10\n'
          '```\n\n'
          'MARKDOWN=true\n'
          'TAG=ok\n'
      )
      res_cl_md = lint_prose.lint_text(
          cl_md, profile='cl-desc', overlay_dir=overlay, use_vale=False
      )
      self.assertEqual(res_cl_md.findings, ())

  def test_vale_no_global_isolation_canary(self):
    with tempfile.TemporaryDirectory() as tmp:
      hostile_xdg = os.path.join(tmp, 'xdg')
      canary_style = os.path.join(hostile_xdg, 'vale', 'styles', 'Canary')
      os.makedirs(canary_style)
      with open(
          os.path.join(canary_style, 'Leak.yml'), 'w', encoding='utf-8'
      ) as f:
        f.write(
            'extends: existence\n'
            'message: "Global config leaked!"\n'
            'level: error\n'
            'tokens:\n'
            '  - canaryword\n'
        )
      hostile_ini = os.path.join(hostile_xdg, 'vale', '.vale.ini')
      with open(hostile_ini, 'w', encoding='utf-8') as f:
        f.write(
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
        res = lint_prose.lint_text(
            'A clean canaryword sentence.\n', use_vale=True
        )
      self.assertIn('vale', res.backends)
      self.assertEqual(
          [f for f in res.findings if f.rule.startswith('Canary.')], []
      )

  def test_missing_vale_graceful_degradation_and_no_vale(self):
    res_missing = lint_prose.lint_text(
        'Clean sentence.\n', use_vale=True, vale_bin='/nonexistent/vale'
    )
    self.assertEqual(res_missing.backends, ('structural',))
    self.assertEqual(
        dict(res_missing.skipped_backends), {'vale': 'binary_not_found'}
    )
    self.assertTrue(res_missing.ok)

    res_disabled = lint_prose.lint_text('Clean sentence.\n', use_vale=False)
    self.assertEqual(res_disabled.backends, ('structural',))
    self.assertEqual(dict(res_disabled.skipped_backends), {})


class CliAndJsonContractTest(unittest.TestCase):
  """Tests CLI exit codes, JSON v1 output, and stdin/file handling."""

  def test_json_v1_schema_and_exit_codes(self):
    with tempfile.TemporaryDirectory() as tmp:
      sample = os.path.join(tmp, 'sample.md')
      with open(sample, 'w', encoding='utf-8') as f:
        f.write('Clean sentence with `HTTP 403` warning.\n')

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
      self.assertEqual(len(payload['findings']), 1)

      out_strict = io.StringIO()
      with mock.patch.object(sys, 'stdout', out_strict):
        rc_strict = lint_prose.main(
            ['--no-vale', '--strict', '--format=json', sample]
        )
      self.assertEqual(rc_strict, 1)
      self.assertFalse(json.loads(out_strict.getvalue())['ok'])

  def test_cli_error_exit_code_2_and_direct_exec(self):
    err = io.StringIO()
    with mock.patch.object(sys, 'stderr', err):
      self.assertEqual(lint_prose.main(['/nonexistent/file.md']), 2)
      self.assertEqual(
          lint_prose.main(['--overlay=/nonexistent/overlay', '-']), 2
      )
      self.assertEqual(lint_prose.main(['--unknown-flag']), 2)

    cli_path = os.path.join(_LINT_PROSE_DIR, 'lint_prose.py')
    proc = subprocess.run(
        [cli_path, '--no-vale', '--format=json', '-'],
        input='Simple prose — with em-dash.\n',
        text=True,
        capture_output=True,
        check=False,
    )
    self.assertEqual(proc.returncode, 1)
    data = json.loads(proc.stdout)
    self.assertEqual(data['counts']['errors'], 1)
    self.assertEqual(data['findings'][0]['file'], '<stdin>')


if __name__ == '__main__':
  unittest.main()
