"""Pure-stdlib unit tests for structural prose rules and document `--stats`."""

import json
import os
import tempfile
import textwrap
import unittest

from . import lint_prose
from . import mask_org
from . import models
from . import prose_ir
from . import rules_structure
from . import test_support


def _by_rule(result: models.LintResult, rule: str) -> list[models.Finding]:
  return [finding for finding in result.findings if finding.rule == rule]


class BacktickDensityTest(unittest.TestCase):

  def test_density_warning_threshold(self):
    words = ' '.join(['word'] * 120)
    result = test_support.lint_structural(f'{words} `one` and `two`.\n')
    density = _by_rule(result, 'backtick-density')
    self.assertEqual(len(density), 1)
    self.assertEqual(density[0].severity, 'warning')
    self.assertTrue(result.ok)

  def test_density_error_threshold(self):
    words = ' '.join(['word'] * 120)
    result = test_support.lint_structural(
        f'{words} `one`, `two`, and `three`.\n'
    )
    errors = [
        finding
        for finding in _by_rule(result, 'backtick-density')
        if finding.severity == 'error'
    ]
    self.assertEqual(len(errors), 1)
    self.assertFalse(result.ok)
    self.assertIn('table, footnote, or appendix', errors[0].fix)

  def test_short_snippet_flags_crowded_sentence(self):
    result = test_support.lint_structural(
        'Use `alpha`, `beta`, and `gamma` right here.\n'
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
    result = test_support.lint_structural(doc)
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

    result = test_support.lint_structural(doc)
    density = _by_rule(result, 'backtick-density')
    self.assertEqual(
        [(finding.line, finding.match) for finding in density],
        [(13, 'alpha')],
        msg=test_support.format_findings(density),
    )


class TypographyAndEmDashTest(unittest.TestCase):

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
    result = test_support.lint_structural(doc)
    em_findings = _by_rule(result, 'em-dash')
    self.assertEqual(
        [(finding.line, finding.match) for finding in em_findings],
        [
            (18, '\u2014'),
            (19, '---'),
            (20, '---'),
            (20, '---'),
        ],
        msg=test_support.format_findings(em_findings),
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
    result = test_support.lint_structural(doc)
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
    result = test_support.lint_structural(doc)
    typo = _by_rule(result, 'typography')
    warnings = [
        finding.match for finding in typo if finding.severity == 'warning'
    ]
    errors = [finding.match for finding in typo if finding.severity == 'error']
    self.assertEqual(warnings, ['\U0001F680', '\u2705'])
    self.assertEqual(errors, ['\u201c', '\u201d', '$$x + y$$', '\\frac'])

  def test_multiline_display_math_block_vs_lone_shell_pid(self):
    doc = 'Current shell PID $$ is logged.\n\n$$\na + b = c\n$$\n'
    result = test_support.lint_structural(doc)
    math_errs = _by_rule(result, 'typography')
    self.assertEqual(
        [(finding.line, finding.match) for finding in math_errs], [(3, '$$')]
    )

  def test_typography_flags_decorative_emoji_on_setext_heading(self):
    doc = '\U0001F680 Launch Plan\n===========\n\nClean body prose.\n'
    result = test_support.lint_structural(doc)
    self.assertEqual(
        [
            (
                finding.line,
                finding.col,
                finding.rule,
                finding.severity,
                finding.match,
            )
            for finding in _by_rule(result, 'typography')
        ],
        [(1, 1, 'typography', 'warning', '\U0001F680')],
        msg=test_support.format_findings(result.findings),
    )

  def test_typography_heading_emoji_col_skips_prefixes(self):
    cases = (
        ('## 1. \U0001F680 Launch\n\nBody prose.\n', 'doc.md', 7),
        ('* TODO \U0001F680 Launch\n\nBody prose.\n', 'doc.org', 8),
    )
    for text, filename, want_col in cases:
      with self.subTest(filename=filename):
        result = test_support.lint_structural(text, filename=filename)
        self.assertEqual(
            [
                (finding.line, finding.col, finding.match)
                for finding in _by_rule(result, 'typography')
            ],
            [(1, want_col, '\U0001F680')],
            msg=test_support.format_findings(result.findings),
        )


class ListsAndFootnotesTest(unittest.TestCase):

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
    result = test_support.lint_structural(clean)
    self.assertEqual(_by_rule(result, 'bold-colon-wall'), [])

  def test_bold_colon_wall_consecutive_error(self):
    wall = (
        '## Findings\n\n'
        '- **One:** First item.\n'
        '- **Two**: Second item.\n'
        '- **Three:** Third item.\n'
        '- **Four:** Fourth item.\n'
    )
    result = test_support.lint_structural(wall)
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
    result = test_support.lint_structural(doc)
    findings = _by_rule(result, 'bold-colon-wall')
    self.assertEqual(
        [(finding.line, finding.severity) for finding in findings],
        [(3, 'warning'), (8, 'warning')],
    )
    self.assertIn(
        'unordered list items use bold-colon leads', findings[0].message
    )
    self.assertIn('Entire paragraph is wrapped in bold', findings[1].message)

  def test_bold_colon_wall_honors_warn_whole_paragraph_toggle(self):
    text = '**This entire paragraph is wrapped in bold formatting.**\n'
    doc = lint_prose.mask_markdown(text)
    enabled = models.BoldColonWallConfig(enabled=True)
    disabled = models.BoldColonWallConfig(
        enabled=True, warn_whole_paragraph=False
    )
    self.assertEqual(
        [
            (finding.line, finding.severity)
            for finding in rules_structure.check_bold_colon_wall(doc, enabled)
        ],
        [(1, 'warning')],
    )
    self.assertEqual(rules_structure.check_bold_colon_wall(doc, disabled), ())

    overlay = {
        'profiles': {
            'human-doc': {'bold_colon_wall': {'warn_whole_paragraph': False}}
        }
    }
    result = test_support.lint_structural(text, overlay=overlay)
    self.assertEqual(
        _by_rule(result, 'bold-colon-wall'),
        [],
        msg=test_support.format_findings(result.findings),
    )

  def test_bold_label_echo_markdown_matches(self):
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
    result = test_support.lint_structural(md_doc)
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
        msg=test_support.format_findings(echoes),
    )

  def test_bold_label_echo_org_matches(self):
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
    org_res = test_support.lint_structural(org_doc, filename='notes.org')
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
        msg=test_support.format_findings(org_echoes),
    )

  def test_bold_label_echo_profiles_and_independent_wall_toggles(self):
    for profile in ('bug', 'cl-desc'):
      with self.subTest(profile=profile):
        sample = 'Update cache\n\n- **Cache:** Cache stores keys.\n'
        prof_res = test_support.lint_structural(
            sample, profile=profile, require_footers=False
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
    echo_off_cfg = test_support.compile_test_config(
        {'profiles': {'human-doc': {'bold_label_echo': {'enabled': False}}}}
    )
    echo_off_res = test_support.lint_structural(
        wall_and_echo, config=echo_off_cfg
    )
    self.assertEqual(_by_rule(echo_off_res, 'bold-label-echo'), [])
    self.assertEqual(len(_by_rule(echo_off_res, 'bold-colon-wall')), 1)

    wall_off_cfg = test_support.compile_test_config({
        'profiles': {
            'human-doc': {
                'bold_colon_wall': {'enabled': False},
                'bold_label_echo': {'enabled': True},
            }
        }
    })
    wall_off_res = test_support.lint_structural(
        wall_and_echo, config=wall_off_cfg
    )
    self.assertEqual(_by_rule(wall_off_res, 'bold-colon-wall'), [])
    self.assertEqual(
        [
            finding.match
            for finding in _by_rule(wall_off_res, 'bold-label-echo')
        ],
        ['Cache'],
    )

  def test_bold_label_echo_markdown_exemptions(self):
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
    md_res = test_support.lint_structural(md_clean)
    self.assertEqual(
        _by_rule(md_res, 'bold-label-echo'),
        [],
        msg=test_support.format_findings(md_res.findings),
    )

  def test_bold_label_echo_org_exemptions(self):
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
    org_res = test_support.lint_structural(org_clean, filename='notes.org')
    self.assertEqual(
        _by_rule(org_res, 'bold-label-echo'),
        [],
        msg=test_support.format_findings(org_res.findings),
    )

  def test_bold_label_echo_suppression_and_style_as_info(self):
    md_suppressed = (
        '<!-- lint-prose: disable-next-line bold-label-echo -->\n'
        '- **Cache:** Cache stores keys.\n'
    )
    org_suppressed = (
        '# lint-prose: disable-next-line bold-label-echo\n'
        '- *Cache:* Cache stores keys.\n'
    )
    self.assertEqual(
        _by_rule(
            test_support.lint_structural(md_suppressed), 'bold-label-echo'
        ),
        [],
    )
    self.assertEqual(
        _by_rule(
            test_support.lint_structural(org_suppressed, filename='notes.org'),
            'bold-label-echo',
        ),
        [],
    )
    cli_disabled = test_support.lint_structural(
        '- **Cache:** Cache stores keys.\n',
        disabled_rules=('bold-label-echo',),
    )
    self.assertEqual(_by_rule(cli_disabled, 'bold-label-echo'), [])

    soft = test_support.lint_structural(
        '- **Cache:** Cache stores keys.\n',
        style_as_info=True,
        strict=True,
    )
    self.assertTrue(soft.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft.findings],
        [('bold-label-echo', 'info')],
    )

  def test_list_lead_count_markdown_and_org_matches(self):
    md_doc = textwrap.dedent("""\
        # Verification

        We add counters to answer three questions:

        - First question
          - Nested detail does not change top-level count
        - Second question
        - Third question

        We split verification in two:

        1. Offline checks
        2. Online telemetry

        First sentence stays quiet. We track 2
        separate failure modes:

        - Timeout spikes
        - Version skew
    """)
    md_res = test_support.lint_structural(md_doc)
    md_hits = _by_rule(md_res, 'list-lead-count')
    self.assertEqual(
        [(f.line, f.col, f.severity, f.match) for f in md_hits],
        [
            (3, 27, 'warning', 'three'),
            (10, 26, 'warning', 'two'),
            (15, 38, 'warning', '2'),
        ],
        msg=test_support.format_findings(md_res.findings),
    )

    org_doc = textwrap.dedent("""\
        #+title: Verification

        * Overview

        The matcher bridges four recurring differences:

        1. Synthetic connectors
        2. Split roads
        3. Retracted segments
        4. Sub-segment parity
    """)
    org_res = test_support.lint_structural(org_doc, filename='plan.org')
    org_hits = _by_rule(org_res, 'list-lead-count')
    self.assertEqual(
        [(f.line, f.col, f.severity, f.match) for f in org_hits],
        [(5, 21, 'warning', 'four')],
        msg=test_support.format_findings(org_res.findings),
    )

  def test_list_lead_count_exemptions(self):
    clean_md = textwrap.dedent("""\
        # Design

        After 3 retries, the worker logs these fields:

        - Request ID
        - Cell name
        - Latency
        - Error code
        - Retry count

        We ran 3 benchmarks last week. Here are the takeaways:

        - Warm cache is flat
        - Cold start drops 10%
        - Memory stays steady

        In Stage 2, we monitor:

        - Tail latency
        - Error rate

        Wait at least 2 minutes before checking:

        - Primary queue
        - Secondary queue

        Compare 2-3 candidate options:

        - Option A
        - Option B

        Pick 2 or 3 signals:

        - Drop rate
        - Miss rate

        The two-way sync covers:

        - Local edits
        - Remote edits

        Inline `2` code is masked before:

        - Alpha
        - Beta

        ## Appendix

        We list two symbols here:

        - Alpha
        - Beta

        ## For agents

        Check two invariants:

        - First invariant
        - Second invariant
    """)
    res = test_support.lint_structural(clean_md)
    self.assertEqual(
        _by_rule(res, 'list-lead-count'),
        [],
        msg=test_support.format_findings(res.findings),
    )

  def test_list_lead_count_profiles_suppression_and_style_as_info(self):
    sample = 'We track two signals:\n\n- Alpha\n- Beta\n'
    spec_res = test_support.lint_structural(sample, profile='agent-spec')
    self.assertEqual(_by_rule(spec_res, 'list-lead-count'), [])

    suppressed_md = (
        '<!-- lint-prose: disable-next-line list-lead-count -->\n' + sample
    )
    self.assertEqual(
        _by_rule(
            test_support.lint_structural(suppressed_md), 'list-lead-count'
        ),
        [],
    )
    suppressed_org = (
        '# lint-prose: disable-next-line list-lead-count\n' + sample
    )
    self.assertEqual(
        _by_rule(
            test_support.lint_structural(suppressed_org, filename='doc.org'),
            'list-lead-count',
        ),
        [],
    )
    cli_disabled = test_support.lint_structural(
        sample, disabled_rules=('list-lead-count',)
    )
    self.assertEqual(_by_rule(cli_disabled, 'list-lead-count'), [])

    soft = test_support.lint_structural(sample, style_as_info=True, strict=True)
    self.assertTrue(soft.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft.findings],
        [('list-lead-count', 'info')],
    )

  def test_nested_bullet_depth_markdown_and_exempt_zones(self):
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
    md_res = test_support.lint_structural(md_doc, profile='human-doc')
    nested_md = _by_rule(md_res, 'nested-bullet-depth')
    self.assertEqual(
        [
            (finding.line, finding.severity, finding.col)
            for finding in nested_md
        ],
        [(12, 'warning', 5), (16, 'warning', 5), (26, 'warning', 6)],
        msg=test_support.format_findings(nested_md),
    )
    self.assertIn('3 levels deep (max 2)', nested_md[0].message)

  def test_nested_bullet_depth_org_tabs_and_noexport(self):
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
    org_res = test_support.lint_structural(
        org_doc, filename='doc.org', profile='human-doc'
    )
    nested_org = _by_rule(org_res, 'nested-bullet-depth')
    self.assertEqual(
        [(finding.line, finding.severity) for finding in nested_org],
        [(5, 'warning'), (8, 'warning')],
        msg=test_support.format_findings(nested_org),
    )

  def test_nested_bullet_depth_markdown_embedded_blocks_and_top_level_resets(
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
    md_res = test_support.lint_structural(md_embedded, profile='human-doc')
    self.assertEqual(
        [
            (finding.line, finding.severity)
            for finding in _by_rule(md_res, 'nested-bullet-depth')
        ],
        [(10, 'warning'), (22, 'warning')],
        msg=test_support.format_findings(md_res.findings),
    )

  def test_nested_bullet_depth_org_embedded_blocks_and_top_level_resets(self):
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
    org_res = test_support.lint_structural(
        org_embedded, filename='doc.org', profile='human-doc'
    )
    self.assertEqual(
        [
            (finding.line, finding.severity)
            for finding in _by_rule(org_res, 'nested-bullet-depth')
        ],
        [(10, 'warning'), (16, 'warning'), (22, 'warning')],
        msg=test_support.format_findings(org_res.findings),
    )

  def test_nested_bullet_depth_profiles_and_suppressions(self):
    deep_md = '- L1\n  - L2\n    - L3\n'
    for profile in ('bug', 'cl-desc'):
      with self.subTest(profile=profile):
        res = test_support.lint_structural(
            'Subject line\n\n' + deep_md,
            profile=profile,
            require_footers=False,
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
            test_support.lint_structural(suppressed_md), 'nested-bullet-depth'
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
            test_support.lint_structural(suppressed_org, filename='doc.org'),
            'nested-bullet-depth',
        ),
        [],
    )

  def test_nested_bullet_depth_style_as_info_and_max_depth_override(self):
    deep_md = '- L1\n  - L2\n    - L3\n'
    soft = test_support.lint_structural(
        deep_md, style_as_info=True, strict=True
    )
    self.assertTrue(soft.ok)
    self.assertEqual(
        [(finding.rule, finding.severity) for finding in soft.findings],
        [('nested-bullet-depth', 'info')],
    )

    depth3_cfg = test_support.compile_test_config(
        {'profiles': {'human-doc': {'nested_list': {'max_depth': 3}}}}
    )
    self.assertEqual(
        _by_rule(
            test_support.lint_structural(deep_md, config=depth3_cfg),
            'nested-bullet-depth',
        ),
        [],
    )
    depth4 = _by_rule(
        test_support.lint_structural(
            deep_md + '      - L4\n', config=depth3_cfg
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
    result = test_support.lint_structural(valid, profile='human-doc')
    self.assertEqual(_by_rule(result, 'footnote-integrity'), [])

  def test_footnote_integrity_flags_duplicate_missing_and_orphan(self):
    broken = (
        'Repeat[^dup] and again[^dup] plus missing[^undef].\n\n'
        '[^dup]: First def.\n'
        '[^dup]: Second def.\n'
        '[^orphan]: Never cited.\n'
    )
    result = test_support.lint_structural(broken, profile='human-doc')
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
        result = test_support.lint_structural(doc, profile=profile)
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
    result = test_support.lint_structural(clean, profile='bug')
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
    result = test_support.lint_structural(bad, profile='bug')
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
    result = test_support.lint_structural(doc, profile='bug')
    self.assertEqual(_by_rule(result, 'details-layer'), [])

  def test_details_layer_flags_code_only_summary_and_ignores_code_tag(self):
    doc = (
        'Use `<details><summary>` when folding.\n\n'
        '<details>\n\n'
        '<summary>See `flag_name`</summary>\n\n'
        'Body.\n\n'
        '</details>\n'
    )
    result = test_support.lint_structural(doc, profile='bug')
    findings = _by_rule(result, 'details-layer')
    self.assertEqual(len(findings), 1)
    self.assertIn('<summary> must be plain text', findings[0].message)


class ProseStatsTest(unittest.TestCase):

  def test_stats_flag_text_and_json_output(self):
    doc = (
        'Short one. '
        'A slightly longer sentence with `token` inside it here.\n\n'
        'Line — dash.\n'
    )
    result = test_support.lint_structural(doc, include_stats=True)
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

    clean_stats = test_support.lint_structural(
        'Clean prose.\n', include_stats=True
    )
    self.assertTrue(
        lint_prose.format_result_text(clean_stats).startswith('stats: ')
    )
    clean_no_stats = test_support.lint_structural(
        'Clean prose.\n', include_stats=False
    )
    self.assertNotIn(
        'stats', json.loads(lint_prose.format_result_json(clean_no_stats))
    )

  def test_stats_edge_cases_and_final_finding_counts(self):
    # Empty and code-fence-only docs produce zero words and 0.0 rate.
    empty_res = test_support.lint_structural('', include_stats=True)
    empty_stats = empty_res.stats
    self.assertIsNotNone(empty_stats)
    self.assertEqual(empty_stats.words, 0)
    self.assertEqual(empty_stats.backticks_per_100w, 0.0)
    self.assertEqual(empty_stats.sentences, 0)
    self.assertEqual(empty_stats.sentence_words_p50, 0)
    self.assertEqual(empty_stats.sentence_words_p90, 0)

    fence_only = test_support.lint_structural(
        '```python\nx = 1\n```\n', include_stats=True
    )
    fence_stats = fence_only.stats
    self.assertIsNotNone(fence_stats)
    self.assertEqual(fence_stats.words, 0)
    self.assertEqual(fence_stats.backticks_per_100w, 0.0)

    # Multi-line wrapped paragraph with inline code span on continuation line.
    wrapped = 'First sentence here.\nSecond line has `code_span` inside it.\n'
    wrapped_res = test_support.lint_structural(wrapped, include_stats=True)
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
          config=test_support.base_config(),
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
    disabled_res = test_support.lint_structural(
        mixed, disabled_rules=('em-dash',), include_stats=True
    )
    disabled_stats = disabled_res.stats
    self.assertIsNotNone(disabled_stats)
    self.assertEqual(disabled_stats.errors, 0)
    self.assertEqual(disabled_stats.warnings, 1)
    self.assertEqual(disabled_stats.info, 0)

    soft_res = test_support.lint_structural(
        mixed, style_as_info=True, include_stats=True
    )
    soft_stats = soft_res.stats
    self.assertIsNotNone(soft_stats)
    self.assertEqual(soft_stats.errors, 0)
    self.assertEqual(soft_stats.warnings, 0)
    self.assertEqual(soft_stats.info, 2)


class ProseIrTest(unittest.TestCase):

  def test_iter_body_paragraphs_excludes_headings_lists_tables_and_blockquotes(
      self,
  ):
    md_text = (
        '# Top Heading\n\n'
        'Setext Heading\n'
        '--------------\n\n'
        '- Bullet item\n'
        '  wrapped bullet line.\n\n'
        '  Loose indented bullet paragraph.\n\n'
        '> Quoted blockquote line.\n\n'
        '| Col | Val |\n'
        '| --- | --- |\n'
        '| a   | b   |\n\n'
        'First body line\n'
        'wraps onto second line.\n\n'
        'Second body paragraph.\n'
    )
    md_doc = lint_prose.mask_markdown(md_text)
    self.assertEqual(
        list(prose_ir.iter_body_paragraphs(md_doc)),
        [(16, 17), (19,)],
    )

    org_text = (
        '#+TITLE: Design Doc\n'
        '#+DESCRIPTION: Short description\n\n'
        '* Section Heading\n\n'
        '- Org bullet\n'
        '  wrapped Org bullet line.\n\n'
        'First Org body line\n'
        'wraps cleanly.\n\n'
        'Second Org body paragraph.\n'
    )
    org_doc = mask_org.mask_org(org_text, filename='doc.org')
    self.assertEqual(
        list(prose_ir.iter_body_paragraphs(org_doc)),
        [(8, 9), (11,)],
    )

  def test_iter_sentences_attaches_inline_code_spans_including_leading_spans(
      self,
  ):
    text = (
        'Runs in `O(log n)` with minimal overhead (e.g. v2.3.1). '
        '`CacheManager` evicts\n'
        'entries after `TTL` expires.\n'
    )
    doc = lint_prose.mask_markdown(text)
    paragraphs = list(prose_ir.iter_body_paragraphs(doc))
    self.assertEqual(paragraphs, [(0, 1)])
    sentences = list(prose_ir.iter_sentences(doc, paragraphs[0]))
    self.assertEqual(len(sentences), 2)

    first, second = sentences
    self.assertEqual((first.line, first.col), (1, 1))
    self.assertEqual([span.content for span in first.code_spans], ['O(log n)'])
    self.assertIn('minimal overhead', first.prose_text)
    self.assertEqual(first.word_count, 11)

    self.assertEqual(
        (second.line, second.col), (1, text.index('`CacheManager`') + 1)
    )
    self.assertEqual(
        [span.content for span in second.code_spans], ['CacheManager', 'TTL']
    )
    self.assertEqual(second.word_count, 6)

  def test_iter_sentences_splits_after_closing_quote_before_code_span(self):
    text = 'He said "stop now." `Runner` exits after `TTL` ends.\n'
    doc = lint_prose.mask_markdown(text)
    sentences = list(prose_ir.iter_sentences(doc, (0,)))
    self.assertEqual(
        [
            (sentence.col, [span.content for span in sentence.code_spans])
            for sentence in sentences
        ],
        [(1, []), (text.index('`Runner`') + 1, ['Runner', 'TTL'])],
    )
    self.assertTrue(sentences[0].prose_text.endswith('now."'))

  def test_compute_doc_prose_metrics_excludes_headings_and_lists_from_sentences(
      self,
  ):
    # An H2 lead keeps the bullet out of H1 top-metadata scanning.
    doc = lint_prose.mask_markdown(
        '## Section\n\n'
        '- Short bullet with `flag`.\n\n'
        'First sentence has five words. '
        'Second sentence has six prose words.\n'
    )
    metrics = prose_ir.compute_doc_prose_metrics(doc)
    self.assertEqual(metrics.sentence_word_counts, (5, 6))
    # Words and spans cover headings and list items too: 1 + 3 + 11 words.
    self.assertEqual(metrics.words, 15)
    self.assertEqual(metrics.code_spans, 1)

  def test_org_keyword_lines_never_merge_into_one_sentence(self):
    keywords = (
        '#+DESCRIPTION: Uses =alpha= and =beta=\n'
        '#+CAPTION: Shows =gamma= here\n\n'
        'Body prose.\n'
    )
    doc = mask_org.mask_org(keywords, filename='doc.org')
    blocks = list(
        prose_ir.iter_prose_blocks(doc, skip_zones=prose_ir.DENSITY_SKIP_ZONES)
    )
    self.assertEqual(blocks, [(0,), (1,), (3,)])
    result = test_support.lint_structural(keywords, filename='doc.org')
    self.assertEqual(
        _by_rule(result, 'backtick-density'),
        [],
        msg=test_support.format_findings(result.findings),
    )

    # Control: the same spans in one body paragraph do crowd one sentence.
    body = 'Uses =alpha= and =beta=\nshows =gamma= here.\n'
    control = test_support.lint_structural(body, filename='doc.org')
    self.assertEqual(
        [finding.line for finding in _by_rule(control, 'backtick-density')],
        [1],
        msg=test_support.format_findings(control.findings),
    )

  def test_whole_paragraph_bold_ignores_headings_lists_and_blockquotes(self):
    md_doc = lint_prose.mask_markdown(
        '## **Bold ATX heading here**\n\n'
        '**Bold Setext heading here**\n'
        '============================\n\n'
        '- **Bold bullet item here**\n'
        '  **Bold wrapped continuation here**\n\n'
        '> **Bold blockquote paragraph here**\n\n'
        '**Actual bold body paragraph here.**\n'
    )
    findings = rules_structure.check_bold_colon_wall(
        md_doc, models.BoldColonWallConfig(enabled=True)
    )
    self.assertEqual(
        [
            (finding.line, finding.rule, finding.severity)
            for finding in findings
        ],
        [(11, 'bold-colon-wall', 'warning')],
        msg=test_support.format_findings(findings),
    )


class ShortProseLimitsTest(unittest.TestCase):

  def _limit_findings(
      self,
      text: str,
      *,
      profile: str = 'review',
      strict: bool = False,
      config: models.CompiledConfig | None = None,
  ) -> tuple[models.LintResult, list[models.Finding]]:
    result = test_support.lint_structural(
        text, profile=profile, strict=strict, config=config
    )
    return result, _by_rule(result, 'short-prose-limits')

  def test_word_count_boundaries(self):
    cfg = test_support.compile_test_config({
        'profiles': {
            'review': {
                'short_prose_limits': {
                    'warn_words': 60,
                    'error_words': 85,
                }
            }
        }
    })
    # Two sentences of 30 words each (60 total) stays clean.
    clean = (' '.join(['word'] * 30) + '. ') * 2 + '\n'
    warn = ' '.join(['word'] * 31) + '. ' + ' '.join(['word'] * 30) + '.\n'
    still_warn = (
        ' '.join(['word'] * 30)
        + '. '
        + ' '.join(['word'] * 28)
        + '. '
        + ' '.join(['word'] * 27)
        + '.\n'
    )
    err = (
        ' '.join(['word'] * 30)
        + '. '
        + ' '.join(['word'] * 28)
        + '. '
        + ' '.join(['word'] * 28)
        + '.\n'
    )
    for label, text, want_sev in (
        ('clean_60', clean, None),
        ('warn_61', warn, 'warning'),
        ('warn_85', still_warn, 'warning'),
        ('error_86', err, 'error'),
    ):
      with self.subTest(case=label):
        _, findings = self._limit_findings(text, profile='review', config=cfg)
        word_hits = [
            f
            for f in findings
            if 'Comment has' in f.message and 'words' in f.message
        ]
        got_sev = word_hits[0].severity if word_hits else None
        self.assertEqual(
            got_sev, want_sev, msg=test_support.format_findings(findings)
        )

  def test_review_default_allows_multi_sentence_comment_within_sentence_cap(
      self,
  ):
    # 5 sentences of 24 words each (120 total, every sentence <= 32 words).
    text = ' '.join([' '.join(['word'] * 24) + '.'] * 5) + '\n'
    res, findings = self._limit_findings(text, profile='review', strict=True)
    self.assertTrue(res.ok, msg=test_support.format_findings(res.findings))
    self.assertEqual(res.findings, ())
    self.assertEqual(findings, [])

  def test_words_per_sentence_boundaries(self):
    for count, want_sev in (
        (32, None),
        (33, 'warning'),
        (50, 'warning'),
        (51, 'error'),
    ):
      with self.subTest(count=count):
        text = ' '.join(['word'] * count) + '.\n'
        _, findings = self._limit_findings(text, profile='review')
        sent_hits = [
            f for f in findings if f.message.startswith('Sentence has')
        ]
        got_sev = sent_hits[0].severity if sent_hits else None
        self.assertEqual(
            got_sev, want_sev, msg=test_support.format_findings(findings)
        )
        if want_sev is not None:
          self.assertIn('Split this into shorter sentences', sent_hits[0].fix)

  def test_sentence_count_boundaries(self):
    cfg = test_support.compile_test_config({
        'profiles': {
            'review': {
                'short_prose_limits': {
                    'warn_sentences': 2,
                    'error_sentences': 3,
                }
            }
        }
    })
    for count, want_sev in ((2, None), (3, 'warning'), (4, 'error')):
      with self.subTest(count=count):
        text = ' '.join(['Short sentence.'] * count) + '\n'
        _, findings = self._limit_findings(text, profile='review', config=cfg)
        hits = [f for f in findings if 'sentences' in f.message]
        got_sev = hits[0].severity if hits else None
        self.assertEqual(
            got_sev, want_sev, msg=test_support.format_findings(findings)
        )

  def test_line_ref_boundaries(self):
    cases = (
        ('one_ref', 'See line 10 here.\n', None),
        ('en_dash_range_is_one', 'See L10\u2013L20 here.\n', None),
        (
            'cache_levels_ignored',
            'Keep L1/L2/L3 caches and L5/L6 clean.\n',
            None,
        ),
        ('slash_prefixed_ignored', 'Check foo/L42 and bar/L99.\n', None),
        ('two_refs_warn', 'See line 10 and L20-L24.\n', 'warning'),
        ('two_ranges_warn', 'See lines 10-12, 20-22.\n', 'warning'),
        ('hash_prefix_counts', 'See #L5 and #L9 here.\n', 'warning'),
        ('three_refs_error', 'See line 10, lines 12-14, and L20.\n', 'error'),
        (
            'comma_and_list_counts_four',
            'Repeats on lines 186, 200, 217, and 247.\n',
            'error',
        ),
    )
    for label, text, want_sev in cases:
      with self.subTest(case=label):
        _, findings = self._limit_findings(text, profile='review')
        hits = [f for f in findings if 'line references' in f.message]
        got_sev = hits[0].severity if hits else None
        self.assertEqual(
            got_sev, want_sev, msg=test_support.format_findings(findings)
        )
    _, list_findings = self._limit_findings(
        'Repeats on lines 186, 200, 217, and 247.\n', profile='review'
    )
    self.assertIn('4 inline line references', list_findings[0].message)

  def test_semicolon_boundaries_and_code_exclusion(self):
    cases = (
        ('zero_ok', 'First clause and second clause.\n', None),
        ('one_warn', 'First clause; second clause.\n', 'warning'),
        ('two_error', 'One; two; three.\n', 'error'),
        ('in_code_ignored', 'Keep `a; b; c; d` inside code.\n', None),
    )
    for label, text, want_sev in cases:
      with self.subTest(case=label):
        _, findings = self._limit_findings(text, profile='review')
        hits = [f for f in findings if 'semicolons' in f.message]
        got_sev = hits[0].severity if hits else None
        self.assertEqual(
            got_sev, want_sev, msg=test_support.format_findings(findings)
        )

  def test_parenthetical_boundaries_and_markdown_link_exclusion(self):
    cases = (
        ('one_ok', 'Check this (one).\n', None),
        ('two_warn', 'Check (one) and (two).\n', 'warning'),
        ('three_error', 'Check (one), (two), and (three).\n', 'error'),
        (
            'markdown_links_ignored',
            (
                'See [a](https://example.com/1), [b](https://example.com/2), '
                'and [c](https://example.com/3) (note).\n'
            ),
            None,
        ),
        (
            'function_calls_ignored',
            'Call foo(x), bar(y), and baz(z) here.\n',
            None,
        ),
        (
            'empty_parens_ignored',
            'Call helper() and other() and third() and () and (   ).\n',
            None,
        ),
        (
            'code_only_parentheticals_count',
            'Check (`foo`) and (`bar`).\n',
            'warning',
        ),
        (
            'unclosed_resets_after_blank_line',
            'See (unclosed here.\n\nCheck (one) and (two).\n',
            'warning',
        ),
        (
            'unclosed_resets_after_non_contiguous_line',
            'See (unclosed here.\n```\ncode\n```\nCheck (one) and (two).\n',
            'warning',
        ),
    )
    for label, text, want_sev in cases:
      with self.subTest(case=label):
        _, findings = self._limit_findings(text, profile='review')
        hits = [f for f in findings if 'parentheticals' in f.message]
        got_sev = hits[0].severity if hits else None
        self.assertEqual(
            got_sev, want_sev, msg=test_support.format_findings(findings)
        )

  def test_unique_backtick_boundaries_and_fix_hint(self):
    cases = (
        ('three_unique_repeated', 'Use `a`, `b`, `c`, and `a` again.\n', None),
        ('four_warn', 'Use `a`, `b`, `c`, and `d`.\n', 'warning'),
        ('six_warn', 'Use `a`, `b`, `c`, `d`, `e`, and `f`.\n', 'warning'),
        (
            'seven_error',
            'Use `a`, `b`, `c`, `d`, `e`, `f`, and `g`.\n',
            'error',
        ),
    )
    for label, text, want_sev in cases:
      with self.subTest(case=label):
        _, findings = self._limit_findings(text, profile='review')
        hits = [f for f in findings if 'unique inline code spans' in f.message]
        got_sev = hits[0].severity if hits else None
        self.assertEqual(
            got_sev, want_sev, msg=test_support.format_findings(findings)
        )
        if want_sev == 'error':
          self.assertIn('drop extra names', hits[0].fix)

  def test_backtick_lead_warning_only(self):
    res, findings = self._limit_findings(
        '`foo` skips validation here.\n', profile='review'
    )
    self.assertTrue(res.ok)
    hits = [
        f
        for f in findings
        if 'starts with a backticked identifier' in f.message
    ]
    self.assertEqual(len(hits), 1)
    self.assertEqual(hits[0].severity, 'warning')

    _, clean_findings = self._limit_findings(
        'Skipping `foo` drops validation.\n', profile='review'
    )
    self.assertEqual(clean_findings, [])

  def test_toml_frontmatter_and_fenced_code_are_masked(self):
    doc = textwrap.dedent("""\
        +++
        path = "//repo/foo.py"
        start_line = 42
        note = "one; two; three; four; line 1; line 2; line 3; line 4"
        +++

        Keep the cache check before returning.

        ```python
        # line 1, line 2, line 3, line 4; a; b; c; d (1) (2) (3) (4)
        # `s1` `s2` `s3` `s4` `s5` `s6` `s7` `s8`
        ```
        """)
    res, findings = self._limit_findings(doc, profile='review', strict=True)
    self.assertTrue(res.ok, msg=test_support.format_findings(res.findings))
    self.assertEqual(findings, [])

  def test_pattern_counts_and_disabled_default_on_other_profiles(self):
    cfg = test_support.compile_test_config({
        'profiles': {
            'review': {
                'short_prose_limits': {
                    'pattern_counts': [{
                        'pattern': r'\bref/\w+',
                        'warn': 1,
                        'message': 'Too many refs ({count}; {limit}).',
                        'fix': 'Cite at most one ref.',
                    }]
                }
            }
        }
    })
    _, one_ref = self._limit_findings(
        'See ref/one here.\n', profile='review', config=cfg
    )
    self.assertEqual(one_ref, [])
    res_two, two_refs = self._limit_findings(
        'See ref/one and ref/two here.\n', profile='review', config=cfg
    )
    self.assertTrue(res_two.ok)
    self.assertEqual(len(two_refs), 1)
    self.assertEqual(two_refs[0].severity, 'warning')
    self.assertIn('Too many refs (2; warn >1).', two_refs[0].message)

    long_text = (' '.join(['word'] * 45) + '. ') * 3 + '\n'
    for profile in ('human-doc', 'chat', 'bug', 'notes'):
      with self.subTest(profile=profile):
        _, findings = self._limit_findings(long_text, profile=profile)
        self.assertEqual(findings, [])

  def test_bare_url_warning_on_review_only(self):
    doc = (
        'See https://example.com/foo and http://example.org/bar for details.\n'
    )
    res = test_support.lint_structural(doc, profile='review')
    self.assertTrue(res.ok, msg=test_support.format_findings(res.findings))
    hits = _by_rule(res, 'bare-url')
    self.assertEqual(
        len(hits), 2, msg=test_support.format_findings(res.findings)
    )
    self.assertEqual(
        [h.match for h in hits],
        [
            'https://example.com/foo',
            'http://example.org/bar',
        ],
    )
    for hit in hits:
      self.assertEqual(hit.severity, 'warning')
      self.assertEqual(
          hit.fix,
          'Wrap the URL in descriptive Markdown link text '
          '(for example, [the style guide](url)).',
      )

    safety_res = test_support.lint_structural(
        doc, profile='review', safety_only=True
    )
    self.assertEqual(_by_rule(safety_res, 'bare-url'), [])

    for profile in ('human-doc', 'chat', 'bug', 'notes'):
      with self.subTest(profile=profile):
        other_res = test_support.lint_structural(doc, profile=profile)
        self.assertEqual(_by_rule(other_res, 'bare-url'), [])

    clean_doc = textwrap.dedent("""\
        +++
        path = "https://example.com/frontmatter"
        start_line = 1
        +++

        See [the guide](https://example.com/md), <https://example.com/angle>,
        and `https://example.com/code`, plus issue/123 and ref/456.

        ```text
        https://example.com/fenced
        ```

        [ref]: https://example.com/ref
        """)
    clean_res = test_support.lint_structural(
        clean_doc, profile='review', strict=True
    )
    self.assertEqual(
        _by_rule(clean_res, 'bare-url'),
        [],
        msg=test_support.format_findings(clean_res.findings),
    )


if __name__ == '__main__':
  unittest.main()
