"""Pure prose typography, em-dash, backtick-density, and bold checks."""

from collections.abc import Sequence
import re

from . import mask_blocks
from . import models
from . import prose_ir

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
_DECORATIVE_EMOJI_CLASS = (
    r'[\U0001F300-\U0001FAFF\u2600-\u26FF\u2700-\u27BF\u2B50\u2B55]'
)
_LEADING_EMOJI_RE = re.compile(rf'^({_DECORATIVE_EMOJI_CLASS})')
_MD_LIST_LEAD_EMOJI_RE = re.compile(
    r'^[ \t]*(?:[-*+]|\d+[.)])[ \t]+(?:\[[ xX]\][ \t]+)?'
    rf'({_DECORATIVE_EMOJI_CLASS})'
)
_ORG_LIST_LEAD_EMOJI_RE = re.compile(
    r'^(?:[ \t]*(?:[-+]|\d+[.)])|[ \t]+\*)[ \t]+(?:\[[ xX-]\][ \t]+)?'
    rf'({_DECORATIVE_EMOJI_CLASS})'
)


def _scan_prose_regex(
    doc: models.MaskedDocument,
    pattern: re.Pattern[str],
    rule: str,
    message: str,
    fix: str,
    *,
    needle: str = '',
    syntax_error: bool = False,
) -> list[models.Finding]:
  """Scans `doc.prose_text` with `pattern` and emits structural findings."""
  if needle and needle not in doc.prose_text:
    return []
  findings: list[models.Finding] = []
  has_placeholder = '{token}' in message
  for match in pattern.finditer(doc.prose_text):
    line_number, column = doc.offset_to_line_col(match.start())
    token = match.group(0)
    rendered = message.format(token=token) if has_placeholder else message
    findings.append(
        models.structural_finding(
            doc,
            line_number,
            column,
            rule,
            token,
            rendered,
            fix,
            syntax_error=syntax_error,
        )
    )
  return findings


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
  left, right = index - 1, index + 1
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


def _heading_leading_emoji(
    heading: models.Heading, prose_line: str
) -> tuple[int, str] | None:
  """Returns `(col, emoji)` if `heading` starts with a decorative emoji."""
  cleaned = mask_blocks.HEADING_NUM_PREFIX_RE.sub('', heading.text)
  emoji_match = _LEADING_EMOJI_RE.match(cleaned)
  if not emoji_match:
    return None
  emoji = emoji_match.group(1)
  pos = heading.raw.find(cleaned)
  if pos == -1 or prose_line[pos : pos + len(emoji)] != emoji:
    return None
  return (pos + 1, emoji)


def check_unicode_em_dashes(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags Unicode em-dashes (U+2014) in masked prose."""
  return tuple(
      _scan_prose_regex(
          doc,
          _UNICODE_EM_DASH_RE,
          'em-dash',
          'Unicode em-dash (U+2014) is disallowed in prose.',
          'Use commas, parentheses, or a spaced ASCII " --- ".',
          needle='\u2014',
      )
  )


def check_unspaced_ascii_em_dashes(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags unspaced or half-spaced ASCII `---` em-dashes in masked prose."""
  return tuple(
      _scan_prose_regex(
          doc,
          _UNSPACED_ASCII_EM_DASH_RE,
          'em-dash',
          'ASCII em-dash "---" must have spaces on both sides.',
          'Add spaces around "---" or rephrase with punctuation.',
          needle='---',
      )
  )


def check_invisible_unicode(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags leading UTF-8 BOM and stray invisible Unicode outside emoji ZWJ."""
  findings: list[models.Finding] = []
  has_bom = doc.source_text.startswith('\ufeff')
  if has_bom:
    findings.append(
        models.structural_finding(
            doc,
            1,
            1,
            'typography',
            'U+FEFF',
            'Unexpected UTF-8 BOM (U+FEFF) at start of document.',
            'Remove the leading byte-order mark.',
            syntax_error=True,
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
        models.structural_finding(
            doc,
            line_number,
            column,
            'typography',
            codepoint_hex,
            f'Invisible or non-standard Unicode character {codepoint_hex}.',
            'Replace with a standard ASCII space or delete it.',
            syntax_error=True,
        )
    )
  return tuple(findings)


def check_markdown_typography(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags curly quotes, raw LaTeX commands/math, and decorative emojis."""
  findings = _scan_prose_regex(
      doc,
      _CURLY_QUOTE_RE,
      'typography',
      'Curly quotation mark found in prose.',
      'Replace with a straight ASCII quote.',
  )
  findings.extend(
      _scan_prose_regex(
          doc,
          _LATEX_CMD_RE,
          'typography',
          'Raw LaTeX command "{token}" found in prose.',
          'Write the math symbol or phrase in plain prose.',
          needle='\\',
          syntax_error=True,
      )
  )

  block_math_indices: list[int] = []
  has_dollars = '$$' in doc.prose_text
  headings_by_line = {heading.line - 1: heading for heading in doc.headings}
  list_emoji_re = (
      _ORG_LIST_LEAD_EMOJI_RE if doc.syntax == 'org' else _MD_LIST_LEAD_EMOJI_RE
  )
  emoji_skip_zones = models.LineZone.TABLE | models.NON_PROSE

  for line_index, line in enumerate(doc.prose_lines):
    if has_dollars and '$$' in line:
      if line.strip(' \t') == '$$':
        block_math_indices.append(line_index)
      else:
        for match in _INLINE_DISPLAY_MATH_RE.finditer(line):
          findings.append(
              models.structural_finding(
                  doc,
                  line_index + 1,
                  match.start() + 1,
                  'typography',
                  match.group(0)[:40],
                  'Raw LaTeX display math ($$...$$) found in prose.',
                  'Write the expression in plain text or a fenced block.',
                  syntax_error=True,
              )
          )
    zone = doc.zones[line_index]
    if zone & emoji_skip_zones:
      continue
    if (heading := headings_by_line.get(line_index)) is not None:
      if found := _heading_leading_emoji(heading, line):
        col, emoji = found
        findings.append(
            models.structural_finding(
                doc,
                line_index + 1,
                col,
                'typography',
                emoji,
                'Avoid decorative leading emojis on headings or lists.',
                'Remove the decorative leading emoji.',
                severity='warning',
            )
        )
    elif zone & models.LineZone.LIST_ITEM:
      if emoji_match := list_emoji_re.match(line):
        findings.append(
            models.structural_finding(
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
        models.structural_finding(
            doc,
            math_line_index + 1,
            doc.prose_lines[math_line_index].find('$$') + 1,
            'typography',
            '$$',
            'Raw LaTeX display math block ($$...$$) found in prose.',
            'Write the formula in plain prose or a code block.',
            syntax_error=True,
        )
    )
  return tuple(findings)


def _check_block_sentence_crowding(
    doc: models.MaskedDocument, block: Sequence[int], max_per_sentence: int
) -> list[models.Finding]:
  """Flags sentences inside one prose block with too many code spans."""
  if (
      sum(len(doc.spans_by_line.get(idx, ())) for idx in block)
      < max_per_sentence
  ):
    return []

  findings: list[models.Finding] = []
  for sentence in prose_ir.iter_sentences(doc, block):
    if len(sentence.code_spans) >= max_per_sentence:
      first = sentence.code_spans[0]
      findings.append(
          models.structural_finding(
              doc,
              first.line,
              first.col,
              'backtick-density',
              first.content,
              f'Sentence contains {len(sentence.code_spans)} inline code spans '
              f'(threshold >= {max_per_sentence}).',
              'Summarize in plain prose or move tokens to a table.',
              severity='warning',
          )
      )
  return findings


def check_backtick_density(
    doc: models.MaskedDocument, cfg: models.BacktickDensityConfig
) -> tuple[models.Finding, ...]:
  """Checks body-prose inline backtick density and per-sentence crowding."""
  findings: list[models.Finding] = []
  eligible_lines: set[int] = set()
  total_words = 0
  body_spans: list[models.CodeSpan] = []

  for line_index, zone in enumerate(doc.zones):
    disabled = doc.suppressions[line_index].disabled_rules
    if (
        (zone & prose_ir.DENSITY_SKIP_ZONES)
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
          models.structural_finding(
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

  for block in prose_ir.iter_prose_blocks(
      doc, skip_zones=prose_ir.DENSITY_SKIP_ZONES, eligible_lines=eligible_lines
  ):
    findings.extend(
        _check_block_sentence_crowding(doc, block, cfg.max_per_sentence)
    )
  return tuple(findings)


def _evaluate_whole_paragraph_bold(
    doc: models.MaskedDocument, paragraph: Sequence[int]
) -> models.Finding | None:
  """Flags a plain body-prose paragraph wrapped entirely in bold formatting."""
  if not paragraph:
    return None
  joined = ' '.join(doc.uncommented_lines[idx].strip() for idx in paragraph)
  markers = ('**', '__', '*') if doc.syntax == 'org' else ('**', '__')
  for marker in markers:
    width = len(marker)
    if len(joined) <= width * 2 or not (
        joined.startswith(marker) and joined.endswith(marker)
    ):
      continue
    inner = joined[width:-width]
    if width == 1 and (inner[0].isspace() or inner[-1].isspace()):
      continue
    if marker not in inner and len(mask_blocks.WORD_RE.findall(inner)) >= 3:
      return models.structural_finding(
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


def check_whole_paragraph_bold(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags plain body-prose paragraphs wrapped entirely in bold formatting."""
  findings: list[models.Finding] = []
  for paragraph in prose_ir.iter_body_paragraphs(doc):
    if para_finding := _evaluate_whole_paragraph_bold(doc, paragraph):
      findings.append(para_finding)
  return tuple(findings)
