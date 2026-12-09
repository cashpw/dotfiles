"""Pure structural prose checks (density, typography, walls, footnotes)."""

from collections.abc import Sequence
import dataclasses
import re

from . import mask_blocks
from . import models

_DENSITY_SKIP = (
    models.NON_PROSE
    | models.LineZone.TABLE
    | models.LineZone.FOOTNOTE
    | models.LineZone.APPENDIX
    | models.LineZone.FOR_AGENTS
    | models.LineZone.DETAILS
)
_WALL_SKIP = (
    models.NON_PROSE
    | models.LineZone.TABLE
    | models.LineZone.FOOTNOTE
    | models.LineZone.TOP_METADATA
)
_DETAILS_CAP_SKIP = (
    models.NON_PROSE | models.LineZone.TABLE | models.LineZone.DETAILS
)

_SENTENCE_SPLIT_RE = re.compile(r'([.!?]+)(?:\s+|$)')
_ABBREV_END_RE = re.compile(
    r'(?:^|\s)(?:e\.g|i\.e|vs|etc|Dr|Mr|Mrs|Ms|Prof|Inc|Ltd|Jr|Sr|St)\.$',
    re.IGNORECASE,
)
_UNICODE_EM_DASH_RE = re.compile(r'\u2014')
_UNSPACED_ASCII_EM_DASH_RE = re.compile(r'(?<!-)(?:(?<=\S)---|---(?=\S))(?!-)')
_CURLY_QUOTE_RE = re.compile(r'[\u201c\u201d\u2018\u2019]')
_INVISIBLE_UNICODE_RE = re.compile(r'[\u200b\u200c\u200d\ufeff\u00a0]')
_INLINE_DISPLAY_MATH_RE = re.compile(
    r'(?<!\\)\$\$(?!\s|\$)\S(?:.*?(?<!\s|\\))?\$\$'
)
_LATEX_CMD_RE = re.compile(
    r'\\(?:text|frac|rightarrow|leftarrow|Rightarrow|cdot|times|'
    r'approx|leq|geq|sum|prod)\b'
)
_LEAD_EMOJI_RE = re.compile(
    r'^[ \t]*(?:#{1,6}[ \t]+(?:\d+(?:\.\d+)*\.?[ \t]+)?|'
    r'(?:[-*+]|\d+[.)])[ \t]+(?:\[[ xX]\][ \t]+)?)'
    r'([\U0001F300-\U0001FAFF\u2600-\u26FF\u2700-\u27BF\u2B50\u2B55])'
)
_BOLD_COLON_ITEM_RE = re.compile(
    r'^[ \t]*[-*+][ \t]+\*\*[^*\n]+?(?::\*\*|\*\*[ \t]*:)'
)
_FOOTNOTE_REF_RE = re.compile(r'\[\^([A-Za-z0-9_-]+)\](?!:)')
_DETAILS_INLINE_SUMMARY_RE = re.compile(
    r'<details(?:\s+[^>]*)?>\s*<summary>', re.IGNORECASE
)
_INLINE_SUMMARY_RE = re.compile(r'<summary>(.*?)</summary>', re.IGNORECASE)
_SUMMARY_FORBIDDEN_RE = re.compile(r'[*`\[<&]')


def _structural_finding(
    doc: models.MaskedDocument,
    line: int,
    col: int,
    rule: str,
    match: str,
    message: str,
    fix: str = '',
    *,
    severity: models.Severity = 'error',
) -> models.Finding:
  return models.Finding(
      file=doc.filename,
      line=line,
      col=col,
      rule=rule,
      severity=severity,
      backend='structural',
      match=match,
      message=message,
      fix=fix,
      non_overridable=False,
  )


def _split_sentence_spans(text: str) -> list[tuple[int, int]]:
  """Splits prose text into half-open sentence character spans."""
  spans: list[tuple[int, int]] = []
  last_end = 0
  for match in _SENTENCE_SPLIT_RE.finditer(text):
    if (
        match.group(1) == '.'
        and _ABBREV_END_RE.search(text[last_end : match.end(1)]) is not None
    ):
      continue
    spans.append((last_end, match.end()))
    last_end = match.end()
  if last_end < len(text):
    spans.append((last_end, len(text)))
  return spans


def _is_emoji_codepoint(char: str) -> bool:
  codepoint = ord(char)
  return (
      0x1F000 <= codepoint <= 0x1FAFF
      or 0x2600 <= codepoint <= 0x27BF
      or 0x2300 <= codepoint <= 0x23FF
      or 0x2B00 <= codepoint <= 0x2BFF
      or codepoint in (0xFE0F, 0x200D)
  )


def _is_emoji_zwj(line: str, index: int) -> bool:
  """Returns True when a zero-width joiner sits between emoji codepoints."""
  left = index - 1
  right = index + 1
  while left >= 0 and line[left] == '\ufe0f':
    left -= 1
  while right < len(line) and line[right] == '\ufe0f':
    right += 1
  return (
      left >= 0
      and right < len(line)
      and _is_emoji_codepoint(line[left])
      and _is_emoji_codepoint(line[right])
  )


def _check_block_sentence_crowding(
    doc: models.MaskedDocument,
    block: Sequence[int],
    max_per_sentence: int,
) -> list[models.Finding]:
  """Flags sentences inside one paragraph block with too many code spans."""
  positioned_spans: list[tuple[int, models.CodeSpan]] = []
  prose_parts: list[str] = []
  offset = 0
  for line_index in block:
    for span in doc.spans_by_line.get(line_index, ()):
      positioned_spans.append((offset + span.col - 1, span))
    prose_line = doc.prose_lines[line_index]
    prose_parts.append(prose_line)
    offset += len(prose_line) + 1
  if len(positioned_spans) < max_per_sentence:
    return []

  findings: list[models.Finding] = []
  for sent_start, sent_end in _split_sentence_spans(' '.join(prose_parts)):
    in_sentence = [
        span for pos, span in positioned_spans if sent_start <= pos < sent_end
    ]
    if len(in_sentence) >= max_per_sentence:
      findings.append(
          _structural_finding(
              doc,
              in_sentence[0].line,
              in_sentence[0].col,
              'backtick-density',
              in_sentence[0].content,
              f'Sentence contains {len(in_sentence)} inline code spans '
              f'(threshold >= {max_per_sentence}).',
              'Summarize in plain prose or move tokens to a table.',
              severity='warning',
          )
      )
  return findings


def check_backtick_density(
    doc: models.MaskedDocument,
    cfg: models.BacktickDensityConfig,
) -> tuple[models.Finding, ...]:
  """Checks body-prose inline backtick density and per-sentence crowding."""
  findings: list[models.Finding] = []
  eligible_lines: set[int] = set()
  total_words = 0
  body_spans: list[models.CodeSpan] = []

  for line_index, zone in enumerate(doc.zones):
    disabled = doc.suppressions[line_index].disabled_rules
    if (
        bool(zone & _DENSITY_SKIP)
        or '*' in disabled
        or 'backtick-density' in disabled
    ):
      continue
    eligible_lines.add(line_index)
    total_words += len(mask_blocks.WORD_RE.findall(doc.prose_lines[line_index]))
    body_spans.extend(doc.spans_by_line.get(line_index, ()))

  if total_words >= cfg.min_words and body_spans:
    rate = (len(body_spans) / total_words) * 100.0
    if rate > cfg.warn_per_100w:
      is_error = rate > cfg.error_per_100w
      if is_error:
        limit = f'max {cfg.error_per_100w:.1f}'
        fix = (
            'Refer to concepts by plain role names and move symbol lists to a '
            'table, footnote, or appendix.'
        )
      else:
        limit = f'warn >{cfg.warn_per_100w:.1f}'
        fix = 'Replace routine backticked names with plain prose roles.'
      findings.append(
          _structural_finding(
              doc,
              body_spans[0].line,
              body_spans[0].col,
              'backtick-density',
              f'{rate:.2f}/100w',
              f'Body prose has {len(body_spans)} inline code spans in '
              f'{total_words} words ({rate:.2f}/100w; {limit}).',
              fix,
              severity='error' if is_error else 'warning',
          )
      )

  paragraphs = mask_blocks.iter_prose_paragraphs(
      doc, skip_zones=_DENSITY_SKIP, eligible_lines=eligible_lines
  )
  for block in paragraphs:
    findings.extend(
        _check_block_sentence_crowding(doc, block, cfg.max_per_sentence)
    )
  return tuple(findings)


def check_unicode_em_dashes(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags Unicode em-dashes (U+2014) in masked prose."""
  if '\u2014' not in doc.prose_text:
    return ()
  findings: list[models.Finding] = []
  for match in _UNICODE_EM_DASH_RE.finditer(doc.prose_text):
    line_number, column = doc.offset_to_line_col(match.start())
    findings.append(
        _structural_finding(
            doc,
            line_number,
            column,
            'em-dash',
            match.group(0),
            'Unicode em-dash (U+2014) is disallowed in prose.',
            'Use commas, parentheses, or a spaced ASCII " --- ".',
        )
    )
  return tuple(findings)


def check_unspaced_ascii_em_dashes(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags unspaced or half-spaced ASCII `---` em-dashes in masked prose."""
  if '---' not in doc.prose_text:
    return ()
  findings: list[models.Finding] = []
  for match in _UNSPACED_ASCII_EM_DASH_RE.finditer(doc.prose_text):
    line_number, column = doc.offset_to_line_col(match.start())
    findings.append(
        _structural_finding(
            doc,
            line_number,
            column,
            'em-dash',
            match.group(0),
            'ASCII em-dash "---" must have spaces on both sides.',
            'Add spaces around "---" or rephrase with punctuation.',
        )
    )
  return tuple(findings)


def check_invisible_unicode(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags leading UTF-8 BOM and stray invisible Unicode outside emoji ZWJ."""
  findings: list[models.Finding] = []
  has_bom = doc.source_text.startswith('\ufeff')
  if has_bom:
    findings.append(
        _structural_finding(
            doc,
            1,
            1,
            'typography',
            'U+FEFF',
            'Unexpected UTF-8 BOM (U+FEFF) at start of document.',
            'Remove the leading byte-order mark.',
        )
    )

  for match in _INVISIBLE_UNICODE_RE.finditer(doc.prose_text):
    char = match.group(0)
    line_number, column = doc.offset_to_line_col(match.start())
    if has_bom and line_number == 1 and column == 1 and char == '\ufeff':
      continue
    if char == '\u200d' and _is_emoji_zwj(
        doc.prose_lines[line_number - 1], column - 1
    ):
      continue
    codepoint_hex = f'U+{ord(char):04X}'
    findings.append(
        _structural_finding(
            doc,
            line_number,
            column,
            'typography',
            codepoint_hex,
            f'Invisible or non-standard Unicode character {codepoint_hex}.',
            'Replace with a standard ASCII space or delete it.',
        )
    )
  return tuple(findings)


def check_markdown_typography(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags curly quotes, raw LaTeX commands/math, and decorative emojis."""
  findings: list[models.Finding] = []
  for match in _CURLY_QUOTE_RE.finditer(doc.prose_text):
    line_number, column = doc.offset_to_line_col(match.start())
    findings.append(
        _structural_finding(
            doc,
            line_number,
            column,
            'typography',
            match.group(0),
            'Curly quotation mark found in prose.',
            'Replace with a straight ASCII quote.',
        )
    )

  if '\\' in doc.prose_text:
    for match in _LATEX_CMD_RE.finditer(doc.prose_text):
      line_number, column = doc.offset_to_line_col(match.start())
      token = match.group(0)
      findings.append(
          _structural_finding(
              doc,
              line_number,
              column,
              'typography',
              token,
              f'Raw LaTeX command "{token}" found in prose.',
              'Write the math symbol or phrase in plain prose.',
          )
      )

  block_math_indices: list[int] = []
  has_dollars = '$$' in doc.prose_text
  for line_index, line in enumerate(doc.prose_lines):
    if has_dollars and '$$' in line:
      if line.strip(' \t') == '$$':
        block_math_indices.append(line_index)
      else:
        for match in _INLINE_DISPLAY_MATH_RE.finditer(line):
          findings.append(
              _structural_finding(
                  doc,
                  line_index + 1,
                  match.start() + 1,
                  'typography',
                  match.group(0)[:40],
                  'Raw LaTeX display math ($$...$$) found in prose.',
                  'Write the expression in plain text or a fenced block.',
              )
          )
    if not (
        doc.zones[line_index]
        & (models.LineZone.TABLE | models.CODE_OR_FRONTMATTER)
    ):
      emoji_match = _LEAD_EMOJI_RE.match(line)
      if emoji_match is not None:
        findings.append(
            _structural_finding(
                doc,
                line_index + 1,
                emoji_match.start(1) + 1,
                'typography',
                emoji_match.group(1),
                'Avoid decorative leading emojis on headings or lists.',
                'Remove the decorative leading emoji.',
                severity='warning',
            )
        )

  for pair_index in range(0, len(block_math_indices) - 1, 2):
    math_line_index = block_math_indices[pair_index]
    findings.append(
        _structural_finding(
            doc,
            math_line_index + 1,
            doc.prose_lines[math_line_index].find('$$') + 1,
            'typography',
            '$$',
            'Raw LaTeX display math block ($$...$$) found in prose.',
            'Write the formula in plain prose or a code block.',
        )
    )
  return tuple(findings)


def _evaluate_bold_colon_list(
    doc: models.MaskedDocument,
    items: Sequence[tuple[int, bool]],
    cfg: models.BoldColonWallConfig,
) -> models.Finding | None:
  """Evaluates one unordered list block for bold-colon wall violations."""
  if not items:
    return None
  max_run = 0
  current_run = 0
  max_start = -1
  run_start = -1
  bold_line_indices: list[int] = []
  for line_index, is_bold in items:
    if is_bold:
      bold_line_indices.append(line_index)
      if current_run == 0:
        run_start = line_index
      current_run += 1
      if current_run > max_run:
        max_run = current_run
        max_start = run_start
    else:
      current_run = 0

  total_items = len(items)
  if max_run >= cfg.error_consecutive:
    return _structural_finding(
        doc,
        max_start + 1,
        1,
        'bold-colon-wall',
        doc.source_lines[max_start].strip()[:40],
        f'Found {max_run} consecutive unordered bold-lead bullets '
        f'(threshold >= {cfg.error_consecutive}).',
        'Convert to connected prose, a table, or plain bullets.',
    )
  if (
      total_items >= cfg.warn_min_list_items
      and (len(bold_line_indices) / total_items) > cfg.warn_ratio
  ):
    first_bold = bold_line_indices[0]
    return _structural_finding(
        doc,
        first_bold + 1,
        1,
        'bold-colon-wall',
        doc.source_lines[first_bold].strip()[:40],
        f'{len(bold_line_indices)} of {total_items} unordered list items use '
        'bold-colon leads.',
        'Use plain unbolded bullets or connected prose.',
        severity='warning',
    )
  return None


def _evaluate_whole_paragraph_bold(
    doc: models.MaskedDocument,
    paragraph: Sequence[int],
) -> models.Finding | None:
  """Flags a plain prose paragraph wrapped entirely in bold formatting."""
  if not paragraph:
    return None
  if mask_blocks.starts_block(doc.uncommented_lines[paragraph[0]]):
    return None
  last_index = paragraph[-1]
  if last_index + 1 < len(doc.zones) and bool(
      doc.zones[last_index + 1] & models.LineZone.SETEXT_UNDERLINE
  ):
    return None

  joined = ' '.join(doc.uncommented_lines[idx].strip() for idx in paragraph)
  for marker in ('**', '__'):
    if (
        len(joined) > 4
        and joined.startswith(marker)
        and joined.endswith(marker)
        and marker not in joined[2:-2]
        and len(mask_blocks.WORD_RE.findall(joined[2:-2])) >= 3
    ):
      return _structural_finding(
          doc,
          paragraph[0] + 1,
          1,
          'bold-colon-wall',
          joined[:40],
          'Entire paragraph is wrapped in bold formatting.',
          'Remove paragraph-wide bolding; use plain prose or a heading.',
          severity='warning',
      )
  return None


def check_bold_colon_wall(
    doc: models.MaskedDocument,
    cfg: models.BoldColonWallConfig,
) -> tuple[models.Finding, ...]:
  """Flags unordered `- **Label:**` walls and whole-paragraph bolding."""
  findings: list[models.Finding] = []
  line_count = len(doc.source_lines)
  current_list: list[tuple[int, bool]] = []

  for line_index, line in enumerate(doc.uncommented_lines):
    if doc.zones[line_index] & _WALL_SKIP:
      finding = _evaluate_bold_colon_list(doc, current_list, cfg)
      if finding is not None:
        findings.append(finding)
      current_list = []
    elif mask_blocks.UNORDERED_ITEM_RE.match(line) is not None:
      current_list.append(
          (line_index, _BOLD_COLON_ITEM_RE.match(line) is not None)
      )
    elif not line.strip():
      lookahead = mask_blocks.next_nonblank_index(
          doc.uncommented_lines, line_index + 1
      )
      continues_list = (
          lookahead < line_count
          and not (
              doc.zones[lookahead]
              & (models.LineZone.TOP_METADATA | models.LineZone.FENCE)
          )
          and mask_blocks.UNORDERED_ITEM_RE.match(
              doc.uncommented_lines[lookahead]
          )
          is not None
      )
      if not continues_list:
        finding = _evaluate_bold_colon_list(doc, current_list, cfg)
        if finding is not None:
          findings.append(finding)
        current_list = []
    elif not (current_list and line.startswith((' ', '\t'))):
      finding = _evaluate_bold_colon_list(doc, current_list, cfg)
      if finding is not None:
        findings.append(finding)
      current_list = []

  trailing_finding = _evaluate_bold_colon_list(doc, current_list, cfg)
  if trailing_finding is not None:
    findings.append(trailing_finding)

  if not cfg.warn_whole_paragraph:
    return tuple(findings)

  for paragraph in mask_blocks.iter_prose_paragraphs(
      doc, skip_zones=_WALL_SKIP
  ):
    para_finding = _evaluate_whole_paragraph_bold(doc, paragraph)
    if para_finding is not None:
      findings.append(para_finding)
  return tuple(findings)


@dataclasses.dataclass(frozen=True, slots=True)
class _FootnoteIndex:
  definitions: dict[str, list[tuple[int, int]]]
  body_references: dict[str, list[tuple[int, int]]]
  all_references: dict[str, list[tuple[int, int]]]


def _extract_footnotes(doc: models.MaskedDocument) -> _FootnoteIndex:
  """Collects footnote definitions and body/all references from `doc`."""
  definitions: dict[str, list[tuple[int, int]]] = {}
  body_references: dict[str, list[tuple[int, int]]] = {}
  all_references: dict[str, list[tuple[int, int]]] = {}
  for line_index, zone in enumerate(doc.zones):
    if zone & models.CODE_OR_FRONTMATTER:
      continue
    def_match = mask_blocks.FOOTNOTE_DEF_RE.match(
        doc.uncommented_lines[line_index]
    )
    if def_match is not None:
      definitions.setdefault(def_match.group(1), []).append(
          (line_index + 1, def_match.start(1) - 1)
      )
    for ref_match in _FOOTNOTE_REF_RE.finditer(doc.prose_lines[line_index]):
      footnote_id = ref_match.group(1)
      position = (line_index + 1, ref_match.start() + 1)
      all_references.setdefault(footnote_id, []).append(position)
      if not (zone & models.LineZone.FOOTNOTE):
        body_references.setdefault(footnote_id, []).append(position)
  return _FootnoteIndex(
      definitions=definitions,
      body_references=body_references,
      all_references=all_references,
  )


def _footnote_findings(
    doc: models.MaskedDocument,
    footnote_id: str,
    positions: Sequence[tuple[int, int]],
    suffix: str,
    message: str,
    fix: str,
) -> list[models.Finding]:
  token = f'[^{footnote_id}]{suffix}'
  return [
      _structural_finding(
          doc, line_number, column, 'footnote-integrity', token, message, fix
      )
      for line_number, column in positions
  ]


def check_banned_footnotes(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags all Markdown footnote references and definitions on a surface."""
  index = _extract_footnotes(doc)
  findings: list[models.Finding] = []
  for footnote_id, positions in index.all_references.items():
    findings.extend(
        _footnote_findings(
            doc,
            footnote_id,
            positions,
            '',
            f'Markdown footnote reference "[^{footnote_id}]" is not supported '
            'on this surface.',
            'Inline the note directly or move details into a section.',
        )
    )
  for footnote_id, positions in index.definitions.items():
    findings.extend(
        _footnote_findings(
            doc,
            footnote_id,
            positions,
            ':',
            f'Markdown footnote definition "[^{footnote_id}]:" is disallowed '
            'on this surface.',
            'Remove the footnote definition and inline the context.',
        )
    )
  return tuple(findings)


def check_footnote_references(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Validates footnote uniqueness, definitions, and orphan references."""
  index = _extract_footnotes(doc)
  findings: list[models.Finding] = []
  for footnote_id, positions in index.body_references.items():
    findings.extend(
        _footnote_findings(
            doc,
            footnote_id,
            positions[1:],
            '',
            f'Duplicate footnote reference "[^{footnote_id}]" in body.',
            'Use a unique footnote ID or cite the point once.',
        )
    )
  for footnote_id, positions in index.definitions.items():
    findings.extend(
        _footnote_findings(
            doc,
            footnote_id,
            positions[1:],
            ':',
            f'Duplicate footnote definition "[^{footnote_id}]:".',
            'Remove or merge the duplicate footnote definition.',
        )
    )
  for footnote_id, positions in index.all_references.items():
    if footnote_id not in index.definitions:
      findings.extend(
          _footnote_findings(
              doc,
              footnote_id,
              positions,
              '',
              f'Footnote reference "[^{footnote_id}]" has no definition.',
              f'Add a "[^{footnote_id}]:" definition or remove the reference.',
          )
      )
  for footnote_id, positions in index.definitions.items():
    if footnote_id not in index.all_references:
      findings.extend(
          _footnote_findings(
              doc,
              footnote_id,
              positions[:1],
              ':',
              f'Orphaned footnote definition "[^{footnote_id}]:" is never '
              'cited.',
              f'Reference "[^{footnote_id}]" in the document or delete it.',
          )
      )
  return tuple(findings)


def _check_summary_plain_text(
    doc: models.MaskedDocument,
    line_number: int,
    column: int,
    summary_text: str,
) -> models.Finding | None:
  if _SUMMARY_FORBIDDEN_RE.search(summary_text) is None:
    return None
  return _structural_finding(
      doc,
      line_number,
      column,
      'details-layer',
      summary_text[:40],
      '<summary> must be plain text without Markdown, HTML, or entities.',
      'Use plain words inside <summary>...</summary>.',
  )


def check_details_layer(
    doc: models.MaskedDocument,
    cfg: models.DetailsLayerConfig,
) -> tuple[models.Finding, ...]:
  """Checks `<details>` spacing, `<summary>` plain text, and above-fold cap."""
  findings: list[models.Finding] = []
  line_count = len(doc.source_lines)

  for line_index, prose_line in enumerate(doc.prose_lines):
    if doc.zones[line_index] & models.CODE_OR_FRONTMATTER:
      continue
    uncommented = doc.uncommented_lines[line_index]
    if _DETAILS_INLINE_SUMMARY_RE.search(prose_line) is not None:
      findings.append(
          _structural_finding(
              doc,
              line_index + 1,
              1,
              'details-layer',
              uncommented.strip()[:40],
              '<details> and <summary> must be on separate lines with a blank '
              'line between them.',
              'Put <details> and <summary> on their own lines with blanks.',
          )
      )
      summary_match = _INLINE_SUMMARY_RE.search(uncommented)
      if summary_match is not None:
        summary_finding = _check_summary_plain_text(
            doc,
            line_index + 1,
            summary_match.start(1) + 1,
            summary_match.group(1),
        )
        if summary_finding is not None:
          findings.append(summary_finding)
      continue

    stripped_prose = prose_line.strip()
    tag = ''
    if mask_blocks.DETAILS_OPEN_RE.fullmatch(stripped_prose) is not None:
      tag = '<details>'
    elif mask_blocks.DETAILS_CLOSE_RE.fullmatch(stripped_prose) is not None:
      tag = '</details>'
    elif _INLINE_SUMMARY_RE.fullmatch(stripped_prose) is not None:
      tag = '<summary>'
      summary_match = _INLINE_SUMMARY_RE.search(uncommented)
      if summary_match is not None:
        summary_finding = _check_summary_plain_text(
            doc,
            line_index + 1,
            summary_match.start(1) + 1,
            summary_match.group(1),
        )
        if summary_finding is not None:
          findings.append(summary_finding)

    if tag:
      for side, neighbor_index in (
          ('before', line_index - 1),
          ('after', line_index + 1),
      ):
        if (
            0 <= neighbor_index < line_count
            and doc.uncommented_lines[neighbor_index].strip()
        ):
          findings.append(
              _structural_finding(
                  doc,
                  line_index + 1,
                  1,
                  'details-layer',
                  uncommented.strip()[:40],
                  f'Missing blank line immediately {side} {tag}.',
                  f'Insert a blank line {side} {tag}.',
              )
          )

  max_backticks = cfg.max_backticks_per_paragraph_above_details
  for paragraph in mask_blocks.iter_prose_paragraphs(
      doc, skip_zones=_DETAILS_CAP_SKIP
  ):
    para_spans: list[models.CodeSpan] = []
    for line_index in paragraph:
      para_spans.extend(doc.spans_by_line.get(line_index, ()))
    if len(para_spans) > max_backticks:
      excess_span = para_spans[max_backticks]
      findings.append(
          _structural_finding(
              doc,
              excess_span.line,
              excess_span.col,
              'details-layer',
              excess_span.content,
              f'Paragraph above <details> has {len(para_spans)} inline code '
              f'spans (max {max_backticks}).',
              'Use plain prose above <details> and move symbols inside.',
          )
      )
  return tuple(findings)
