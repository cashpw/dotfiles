"""Pure-stdlib unit tests for Markdown, Org, email, and commit masking."""

import unittest

from . import engine
from . import lint_prose
from . import mask_blocks
from . import mask_inline
from . import mask_org
from . import models
from . import rules_cl
from . import test_support
from . import vale


def _rules(result: models.LintResult) -> list[str]:
  return [finding.rule for finding in result.findings]


def _by_rule(result: models.LintResult, rule: str) -> list[models.Finding]:
  return [finding for finding in result.findings if finding.rule == rule]


class MarkdownMaskingTest(unittest.TestCase):

  def test_mask_markdown_conserves_line_counts_and_char_lengths(self):
    cases = (
        ('empty', ''),
        ('frontmatter_and_bom', '\ufeff---\ntitle: x\n---\n\nBody.\n'),
        ('toml_frontmatter_and_bom', '\ufeff+++\npath = "a"\n+++\n\nBody.\n'),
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

  def test_toml_frontmatter_masked_and_diff_headers_untouched(self):
    valid = '+++\npath = "src/a.py"\nstart_line = 10\n+++\n\nBody text.\n'
    doc = lint_prose.mask_markdown(valid)
    for idx in range(4):
      self.assertTrue(doc.zones[idx] & models.LineZone.FRONTMATTER)
      self.assertEqual(
          doc.uncommented_lines[idx], ' ' * len(doc.source_lines[idx])
      )
    self.assertFalse(doc.zones[5] & models.LineZone.FRONTMATTER)
    self.assertEqual(doc.uncommented_lines[5], 'Body text.')

    untouched_cases = (
        ('diff_header', '+++ b/cache.py\n@@ -1 +1 @@\n+++\nBody.\n'),
        ('unclosed', '+++\npath = "a.py"\nBody.\n'),
        ('mismatched_yaml_close', '+++\npath = "a.py"\n---\nBody.\n'),
        ('trailing_tokens_on_close', '+++\npath = "a.py"\n+++ extra\nBody.\n'),
    )
    for name, text in untouched_cases:
      with self.subTest(case=name):
        untouched = lint_prose.mask_markdown(text)
        self.assertFalse(
            any(zone & models.LineZone.FRONTMATTER for zone in untouched.zones)
        )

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
    result = test_support.lint_structural(doc)
    self.assertTrue(
        result.ok, msg=test_support.format_findings(result.findings)
    )
    self.assertEqual(result.findings, ())

  def test_multi_backtick_span_wraps_literal_html_comment(self):
    doc = (
        'Use `` `<!-- keep -->` `` to document comments.\n\n'
        'This em-dash — must still fire because the comment was in code.\n'
    )
    result = test_support.lint_structural(doc)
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
    result = test_support.lint_structural(doc)
    self.assertEqual(
        result.findings, (), msg=test_support.format_findings(result.findings)
    )

  def test_mismatched_table_column_count_not_marked_as_table(self):
    doc = 'Col A | Col B\n--- | --- | ---\n'
    masked = lint_prose.mask_markdown(doc)
    self.assertFalse(bool(masked.zones[0] & models.LineZone.TABLE))
    self.assertFalse(bool(masked.zones[1] & models.LineZone.TABLE))

  def test_inline_backticked_details_does_not_bypass_above_fold_safety(self):
    # `<details>` in inline code must not open LineZone.DETAILS.
    bug_text = (
        'Use `<details>` to fold verbose logs.\n\n'
        'See https://example.org/internal-spec.md and trivial bug text.\n'
    )
    masked = lint_prose.mask_markdown(bug_text)
    self.assertFalse(bool(masked.zones[0] & models.LineZone.DETAILS))
    self.assertFalse(bool(masked.zones[2] & models.LineZone.DETAILS))

    result = test_support.lint_structural(
        bug_text,
        profile='bug',
        safety_only=True,
        config=test_support.synthetic_overlay_config(),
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

    result = test_support.lint_structural(text)
    self.assertEqual(_by_rule(result, 'backticked-prose'), [])

  def test_link_def_regex_preserves_bracket_prose_and_matches_real_defs(self):
    prose = (
        '[NOTE]: this race condition is benign and trivial.\n'
        '[NOTE]: benign\n'
        '[NOTE]: http://example.org is broken — fix it.\n'
    )
    masked_prose = lint_prose.mask_markdown(prose)
    self.assertIn('trivial', masked_prose.prose_lines[0])
    self.assertIn('benign', masked_prose.prose_lines[1])
    self.assertIn('\u2014', masked_prose.prose_lines[2])

    result = test_support.lint_structural(
        prose,
        profile='bug',
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(
        [(finding.rule, finding.line) for finding in result.findings],
        [('dismissive-triage', 1), ('em-dash', 3)],
        msg=test_support.format_findings(result.findings),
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

  def test_markdown_headings_and_list_item_zones(self):
    md_text = (
        '# Top Title ##\n\n'
        'Setext Level One\n'
        '================\n\n'
        'Setext Level Two\n'
        '----------------\n\n'
        '## 2. Details\n\n'
        '- Bullet item one\n'
        '  wrapped continuation line.\n\n'
        '  Indented loose paragraph.\n\n'
        '1. Ordered item.\n\n'
        '> Quoted line.\n\n'
        'Plain body paragraph.\n\n'
        '```markdown\n'
        '# Not a heading\n'
        '- Not a list item\n'
        '```\n'
    )
    doc = lint_prose.mask_markdown(md_text)
    self.assertEqual(
        doc.headings,
        (
            models.Heading(1, 1, 'Top Title', '# Top Title ##'),
            models.Heading(3, 1, 'Setext Level One', 'Setext Level One'),
            models.Heading(6, 2, 'Setext Level Two', 'Setext Level Two'),
            models.Heading(9, 2, '2. Details', '## 2. Details'),
        ),
    )
    for heading_idx in (0, 2, 5, 8):
      self.assertTrue(bool(doc.zones[heading_idx] & models.LineZone.HEADING))
      self.assertFalse(bool(doc.zones[heading_idx] & models.NON_PROSE))
    for list_idx in (10, 11, 13, 15):
      self.assertTrue(bool(doc.zones[list_idx] & models.LineZone.LIST_ITEM))
      self.assertFalse(bool(doc.zones[list_idx] & models.NON_PROSE))
    self.assertFalse(bool(doc.zones[17] & models.LineZone.LIST_ITEM))
    self.assertEqual(doc.zones[19], models.LineZone.NONE)
    self.assertFalse(bool(doc.zones[22] & models.LineZone.HEADING))
    self.assertFalse(bool(doc.zones[23] & models.LineZone.LIST_ITEM))

  def test_markdown_list_item_ends_at_comment_led_unindented_prose(self):
    doc = lint_prose.mask_markdown(
        '- Item one\n\n<!-- note --> Prose after the comment.\n'
    )
    self.assertTrue(bool(doc.zones[0] & models.LineZone.LIST_ITEM))
    self.assertFalse(bool(doc.zones[2] & models.LineZone.LIST_ITEM))

  def test_markdown_list_item_embedded_vs_top_level_blocks(self):
    embedded = lint_prose.mask_markdown(
        '- Item\n\n'
        '  ```sh\n'
        '  echo hi\n'
        '  ```\n\n'
        '  Still in the item.\n\n'
        '```sh\n'
        'echo top\n'
        '```\n\n'
        '  Indented after a top-level fence.\n'
    )
    self.assertTrue(bool(embedded.zones[2] & models.LineZone.FENCE))
    self.assertTrue(bool(embedded.zones[6] & models.LineZone.LIST_ITEM))
    self.assertTrue(bool(embedded.zones[8] & models.LineZone.FENCE))
    self.assertFalse(bool(embedded.zones[12] & models.LineZone.LIST_ITEM))

    cases = {
        'table': '- Item\n\n| A | B |\n| - | - |\n| 1 | 2 |\n\n  After.\n',
        'rule': '- Item\n\n---\n\n  After.\n',
        'blockquote': '- Item\n\n> Quote.\n\n  After.\n',
        'link def': '- Item\n\n[ref]: https://ex.org\n\n  After.\n',
        'heading': '- Item\n\n## Next\n\n  After.\n',
    }
    for name, text in cases.items():
      with self.subTest(boundary=name):
        doc = lint_prose.mask_markdown(text)
        last = len(doc.source_lines) - 1
        self.assertEqual(doc.source_lines[last], '  After.')
        self.assertTrue(bool(doc.zones[0] & models.LineZone.LIST_ITEM))
        self.assertFalse(bool(doc.zones[last] & models.LineZone.LIST_ITEM))


class OrgMaskingTest(unittest.TestCase):

  def test_org_list_item_embedded_vs_top_level_blocks(self):
    doc = mask_org.mask_org(
        '- Org item\n\n'
        '  #+begin_src sh\n'
        '  echo hi\n'
        '  #+end_src\n\n'
        '  Still in the Org item.\n\n'
        '#+begin_quote\n'
        'Quoted.\n'
        '#+end_quote\n\n'
        '  Indented after a top-level quote.\n',
        filename='notes.org',
    )
    self.assertTrue(bool(doc.zones[2] & models.LineZone.FENCE))
    self.assertTrue(bool(doc.zones[6] & models.LineZone.LIST_ITEM))
    self.assertTrue(bool(doc.zones[9] & models.LineZone.QUOTE))
    self.assertFalse(bool(doc.zones[12] & models.LineZone.LIST_ITEM))

    for name, text in {
        'rule': '- Org item\n\n-----\n\n  After.\n',
        'heading': '- Org item\n\n* Next\n\n  After.\n',
    }.items():
      with self.subTest(boundary=name):
        reset = mask_org.mask_org(text, filename='notes.org')
        self.assertTrue(bool(reset.zones[0] & models.LineZone.LIST_ITEM))
        self.assertFalse(bool(reset.zones[4] & models.LineZone.LIST_ITEM))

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

  def test_org_file_runs_structural_checks_and_masks_src_blocks(self):
    org_doc = (
        '* Heading with *stars* and =verbatim=\n\n'
        '#+BEGIN_SRC python\n'
        'x = "— foo---bar"\n'
        '#+END_SRC\n\n'
        'Prose with https://example.org/?utm_source=openai and foo---bar.\n'
        'Stray nbsp\u00a0here and Unicode — dash.\n'
    )
    result = test_support.lint_structural(org_doc, filename='notes.org')
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [
            (7, 'ai-url-leak'),
            (7, 'em-dash'),
            (8, 'typography'),
            (8, 'em-dash'),
        ],
        msg=test_support.format_findings(result.findings),
    )
    self.assertEqual(
        [finding for finding in result.findings if finding.line == 4], []
    )

  def test_org_file_runs_all_pattern_scopes_outside_src_blocks(self):
    org_doc = (
        '* Notes\n\n'
        '#+BEGIN_SRC text\n'
        'I hope this helps. This is trivial.\n'
        '#+END_SRC\n\n'
        'I hope this helps. This bug is trivial.\n'
    )
    result = test_support.lint_structural(
        org_doc,
        filename='notes.org',
        profile='bug',
        safety_only=True,
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(7, 'chatbot-residue'), (7, 'dismissive-triage')],
        msg=test_support.format_findings(result.findings),
    )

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

    result = test_support.lint_structural(org_text, filename='doc.org')
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(12, 'em-dash')],
        msg=test_support.format_findings(result.findings),
    )

  def test_exact_block_names_dynamic_quote_wrappers_and_fixed_width(self):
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

    result = test_support.lint_structural(
        org_text,
        filename='doc.org',
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(17, 'internal-spec-leak'), (20, 'em-dash')],
        msg=test_support.format_findings(result.findings),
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

    result = test_support.lint_structural(org_text, filename='design.org')
    self.assertEqual(
        [
            (finding.line, finding.col, finding.rule)
            for finding in result.findings
        ],
        [(1, 17, 'em-dash')],
        msg=test_support.format_findings(result.findings),
    )

    md_top_meta = (
        '# Design Doc\n\n'
        '- Status: `draft` | `review` | `current` | `obsolete`\n\n'
        '## Summary\n\n'
        'Plain prose body with twenty plus ordinary English words and zero '
        'inline code spans anywhere inside this paragraph body.\n'
    )
    md_result = test_support.lint_structural(md_top_meta)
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

    result = test_support.lint_structural(org_text, filename='doc.org')
    self.assertEqual(_by_rule(result, 'em-dash'), [])
    self.assertEqual(
        [
            (finding.line, finding.match)
            for finding in _by_rule(result, 'backticked-prose')
        ],
        [(11, 'HTTP 403')],
    )

  def test_org_level1_sections_appendix_for_agents_and_noexport(self):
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

    result = test_support.lint_structural(
        org_text,
        filename='doc.org',
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(23, 'internal-spec-leak'), (23, 'backtick-density')],
        msg=test_support.format_findings(result.findings),
    )

  def test_org_typography_bold_colon_wall_footnotes_and_shortlinks(self):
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
    result = test_support.lint_structural(
        org_text, filename='doc.org', profile='human-doc'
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
    bug_result = test_support.lint_structural(
        bug_org,
        filename='bug.org',
        profile='bug',
        config=test_support.synthetic_overlay_config(),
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
    vale_in = vale.prepare_vale_input(doc).split('\n')
    self.assertEqual(len(vale_in), len(doc.source_lines))
    self.assertEqual(vale_in[0], '#+title: Keep This Title')
    for blank_idx in range(1, 16):
      self.assertEqual(vale_in[blank_idx], '', msg=f'line {blank_idx + 1}')
    self.assertEqual(vale_in[16], '* Visible')
    self.assertEqual(vale_in[22], '# vale off')

    structural = engine.lint_document(
        doc, test_support.base_config(), profile='human-doc'
    )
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

  def test_org_headings_list_items_and_inline_tokens(self):
    org_text = (
        '* TODO [#A] 1. Overview :work:plan:\n'
        '** Subheading\n'
        '- First Org bullet\n'
        '  wrapped Org continuation.\n\n'
        '  Loose indented Org paragraph.\n\n'
        'Plain Org body paragraph.\n'
        '* Hidden :noexport:\n'
        '- Skipped bullet\n'
    )
    doc = mask_org.mask_org(org_text, filename='notes.org')
    self.assertEqual(
        doc.headings,
        (
            models.Heading(
                1, 1, '1. Overview', '* TODO [#A] 1. Overview :work:plan:'
            ),
            models.Heading(2, 2, 'Subheading', '** Subheading'),
        ),
    )
    self.assertTrue(bool(doc.zones[0] & models.LineZone.HEADING))
    self.assertTrue(bool(doc.zones[1] & models.LineZone.HEADING))
    self.assertFalse(bool(doc.zones[0] & models.NON_PROSE))
    for list_idx in (2, 3, 5):
      self.assertTrue(bool(doc.zones[list_idx] & models.LineZone.LIST_ITEM))
      self.assertFalse(bool(doc.zones[list_idx] & models.NON_PROSE))
    self.assertEqual(doc.zones[7], models.LineZone.NONE)
    self.assertFalse(bool(doc.zones[9] & models.LineZone.LIST_ITEM))

    line = (
        'See =a=, [[https://ex.org][desc =b=]], [cite:@k], [fn:1], '
        'and src_py{x}.\n'
    ).rstrip('\n')
    basic_tokens = list(mask_org.iter_org_inline_tokens(line))
    self.assertEqual(
        [(tok.kind, line[tok.start : tok.end]) for tok in basic_tokens],
        [
            ('code', '=a='),
            ('link', '[[https://ex.org][desc =b=]]'),
            ('code', '=b='),
            ('cite', '[cite:@k]'),
        ],
    )
    full_tokens = list(
        mask_org.iter_org_inline_tokens(line, include_footnotes_and_src=True)
    )
    self.assertEqual(
        [(tok.kind, line[tok.start : tok.end]) for tok in full_tokens],
        [
            ('code', '=a='),
            ('link', '[[https://ex.org][desc =b=]]'),
            ('code', '=b='),
            ('cite', '[cite:@k]'),
            ('fn', '[fn:1]'),
            ('src', 'src_py{x}'),
        ],
    )

  def test_org_description_and_caption_prose_keywords(self):
    org_text = (
        '#+TITLE: Design Doc\n'
        '#+DESCRIPTION: Overview — with =HTTP 403= token\n\n'
        '- Status: =draft= | =review= | =current= | =obsolete=\n\n'
        '* Data\n\n'
        '#+CAPTION: Table — latency with =P95=\n'
        '| Metric | Value |\n'
        '|--------+-------|\n'
        '| p50    | 12 ms |\n'
    )
    doc = mask_org.mask_org(org_text, filename='design.org')
    self.assertEqual(doc.zones[1], models.LineZone.NONE)
    self.assertEqual(doc.zones[7], models.LineZone.NONE)
    self.assertTrue(bool(doc.zones[3] & models.LineZone.TOP_METADATA))
    self.assertEqual(len(doc.prose_lines[1]), len(doc.source_lines[1]))
    self.assertEqual(len(doc.prose_lines[7]), len(doc.source_lines[7]))
    self.assertNotIn('#+DESCRIPTION:', doc.prose_lines[1])
    self.assertNotIn('#+CAPTION:', doc.prose_lines[7])

    result = test_support.lint_structural(org_text, filename='design.org')
    self.assertEqual(
        [
            (finding.line, finding.col, finding.rule, finding.match)
            for finding in result.findings
        ],
        [
            (2, 25, 'em-dash', '\u2014'),
            (2, 32, 'backticked-prose', 'HTTP 403'),
            (8, 18, 'em-dash', '\u2014'),
            (8, 33, 'backticked-prose', 'P95'),
        ],
        msg=test_support.format_findings(result.findings),
    )


class EmailAndCommitMaskingTest(unittest.TestCase):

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
    vale_lines = vale.prepare_vale_input(doc).split('\n')
    self.assertEqual(len(vale_lines), len(doc.source_lines))
    for blank_idx in (0, 1, 2, 3, 4, 7, 8, 10, 11, 12, 16, 17):
      self.assertEqual(vale_lines[blank_idx], '', msg=f'line {blank_idx + 1}')
    self.assertEqual(vale_lines[14], 'Reply body with — dash.')

    result = test_support.lint_structural(
        email_text, filename='*unsent mail*', syntax='email'
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(15, 'em-dash')],
        msg=test_support.format_findings(result.findings),
    )

  def test_mask_email_preserves_headerless_note_colon_body(self):
    body_only = 'Note: keep this — dash.\nSecond line.\n'
    result = test_support.lint_structural(
        body_only, filename='draft', syntax='email'
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in result.findings],
        [(1, 'em-dash')],
    )

  def test_mask_email_blank_line_headers_and_quote_safety_parity(self):
    single_known = 'Subject: Re: Utilize — synergy\n\nBody with — dash.\n'
    known_doc = mask_inline.mask_email(single_known, filename='draft')
    self.assertTrue(bool(known_doc.zones[0] & models.LineZone.FRONTMATTER))
    known_result = test_support.lint_structural(
        single_known, filename='draft', syntax='email'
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
    two_result = test_support.lint_structural(
        two_headers, filename='draft', syntax='email'
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in two_result.findings],
        [(4, 'em-dash')],
    )

    single_unknown_blank = 'Note: keep this — dash.\n\nSecond paragraph.\n'
    unknown_doc = mask_inline.mask_email(single_unknown_blank, filename='draft')
    self.assertEqual(unknown_doc.zones[0], models.LineZone.NONE)
    unknown_result = test_support.lint_structural(
        single_unknown_blank, filename='draft', syntax='email'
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
    self.assertEqual(vale.prepare_vale_input(quoted_doc).split('\n')[2], '')
    quoted_result = test_support.lint_structural(
        quoted_leak,
        filename='*unsent mail*',
        syntax='email',
        config=test_support.synthetic_overlay_config(),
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
    vale_lines = vale.prepare_vale_input(doc).split('\n')
    self.assertEqual(vale_lines[11], 'Trailing prose with — dash.')
    self.assertEqual(vale_lines[13], '')
    self.assertEqual(vale_lines[14], '')

    result = test_support.lint_structural(
        email_text, filename='*unsent mail*', syntax='email'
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
    quoted_result = test_support.lint_structural(
        quoted_markdown, filename='draft', syntax='email'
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
    header_result = test_support.lint_structural(
        folded_header, filename='draft', syntax='email'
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
    compiled = test_support.synthetic_overlay_config()
    jj_commit = (
        'Update parser masks\n\n'
        'Handles Org and commit comments cleanly.\n\n'
        'TAG=ok\n\n'
        'JJ: This commit contains the following changes:\n'
        'JJ:     M foo---bar.py — ignored\n'
    )
    jj_result = test_support.lint_structural(
        jj_commit,
        filename='edit.jjdescription',
        profile='cl-desc',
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
    vale_lines = vale.prepare_vale_input(doc_git).split('\n')
    self.assertEqual(vale_lines[0], 'Fix retry jitter')
    self.assertEqual(vale_lines[2], '## What?')
    for blank_idx in range(6, len(vale_lines)):
      self.assertEqual(vale_lines[blank_idx], '')

    git_cl_result = test_support.lint_structural(
        git_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        require_footers=False,
        config=compiled,
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in git_cl_result.findings],
        [(3, 'cl-hygiene')],
    )

  def test_commit_fenced_comments_stay_inside_fence_and_locate_footers(self):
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
    spans_from_zones = rules_cl.locate_cl_trailers_and_footers(
        commit_doc.source_lines,
        ('TRAILER:',),
        zones=commit_doc.zones,
        syntax='commit',
    )
    spans_fallback = rules_cl.locate_cl_trailers_and_footers(
        commit_doc.source_lines,
        ('TRAILER:',),
        syntax='commit',
    )
    self.assertEqual(spans_from_zones, spans_fallback)
    self.assertEqual(spans_from_zones.ignored_indices, frozenset())
    self.assertEqual(
        spans_from_zones.footer_values, frozenset({'MARKDOWN=true', 'TAG=ok'})
    )
    vale_lines = vale.prepare_vale_input(
        commit_doc, cl_footer_spans=spans_from_zones
    ).split('\n')
    self.assertEqual(vale_lines[11], 'Trailing prose with — dash.')

    commit_result = test_support.lint_structural(
        fenced_commit,
        filename='COMMIT_EDITMSG',
        profile='cl-desc',
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in commit_result.findings],
        [(12, 'em-dash')],
    )

  def test_commit_opening_fence_before_subject_reports_subject_line_and_fixes(
      self,
  ):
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

  def test_markdown_cl_desc_treats_hash_lines_as_content_not_commit_comments(
      self,
  ):
    markdown_cl = (
        '# Markdown heading subject.\n\n'
        'Body text.\n\n'
        'TAG=ok\n'
        '# trailing note after footer\n'
    )
    markdown_result = test_support.lint_structural(
        markdown_cl,
        filename='<cl-desc>',
        profile='cl-desc',
        config=test_support.synthetic_overlay_config(),
    )
    self.assertEqual(
        [(finding.line, finding.rule) for finding in markdown_result.findings],
        [(1, 'cl-hygiene'), (6, 'cl-required-footer')],
    )


if __name__ == '__main__':
  unittest.main()
