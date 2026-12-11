"""Pure structural prose checks (density, typography, walls, footnotes)."""

from collections.abc import Iterable, Sequence
import dataclasses
import math
import re

from . import mask_blocks
from . import models

_DENSITY_SKIP = (
    models.NON_PROSE
    | models.LineZone.TABLE
    | models.LineZone.FOOTNOTE
    | models.LineZone.APPENDIX
    | models.LineZone.FOR_AGENTS
    | models.LineZone.TOP_METADATA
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
_NESTED_LIST_EMBEDDED_ZONES = (
    models.LineZone.FENCE | models.LineZone.TABLE | models.LineZone.QUOTE
)
_NESTED_LIST_RESET_ZONES = _DENSITY_SKIP & ~_NESTED_LIST_EMBEDDED_ZONES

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
_ORG_LEAD_EMOJI_RE = re.compile(
    rf'^(?:\*+[ \t]+(?:{mask_blocks.ORG_TODO_PREFIX_PATTERN})?'
    rf'(?:{mask_blocks.ORG_PRIORITY_PREFIX_PATTERN})?'
    r'(?:\d+(?:\.\d+)*\.?[ \t]+)?|'
    r'(?:[ \t]*(?:[-+]|\d+[.)])|[ \t]+\*)[ \t]+(?:\[[ xX-]\][ \t]+)?)'
    r'([\U0001F300-\U0001FAFF\u2600-\u26FF\u2700-\u27BF\u2B50\u2B55])'
)
_BOLD_COLON_ITEM_RE = re.compile(
    r'^[ \t]*[-*+][ \t]+\*\*[^*\n]+?(?::\*\*|\*\*[ \t]*:)'
)
_ORG_BOLD_COLON_ITEM_RE = re.compile(
    r'^(?:[ \t]*[-+]|[ \t]+\*)[ \t]+'
    r'(?:\*\*[^*\n]+?(?::\*\*|\*\*[ \t]*:)|'
    r'\*[^\s*\n][^*\n]*?(?::\*|(?<!\s)\*[ \t]*:))'
)
_MD_BOLD_LABEL_RE = re.compile(
    r'^[ \t]*(?:[-*+]|\d+[.)])[ \t]+(?:\[[ xX]\][ \t]+)?'
    r'\*\*([^\n*]+?)(?::\*\*|\*\*[ \t]*:)[ \t]*'
)
_ORG_BOLD_LABEL_RE = re.compile(
    r'^(?:[ \t]*(?:[-+]|\d+[.)])|[ \t]+\*)[ \t]+(?:\[[ xX-]\][ \t]+)?'
    r'(?:\*\*([^\n*]+?)(?::\*\*|\*\*[ \t]*:)|'
    r'\*([^\s*\n][^*\n]*?)(?::\*|(?<!\s)\*[ \t]*:))[ \t]*'
)
_ORG_INLINE_CODE_RE = re.compile(r'=[^=\s][^=]*=|~[^~\s][^~]*~')
_LEADING_ARTICLES: frozenset[str] = frozenset({'a', 'an', 'the'})
_FOOTNOTE_REF_RE = re.compile(r'\[\^([A-Za-z0-9_-]+)\](?!:)')
_ORG_FOOTNOTE_TOKEN_RE = re.compile(
    r'\[fn:(?:([A-Za-z0-9_-]+)(?::([^\]]*))?|:([^\]]*))\]'
)
_DETAILS_INLINE_SUMMARY_RE = re.compile(
    r'<details(?:\s+[^>]*)?>\s*<summary>', re.IGNORECASE
)
_INLINE_SUMMARY_RE = re.compile(r'<summary>(.*?)</summary>', re.IGNORECASE)
_SUMMARY_FORBIDDEN_RE = re.compile(r'[*`\[<&]')


def _finding(
    doc: models.MaskedDocument,
    line: int,
    col: int,
    rule: str,
    match: str,
    message: str,
    fix: str = '',
    *,
    severity: models.Severity = 'error',
    syntax_error: bool = False,
) -> models.Finding:
  return models.Finding(
      doc.filename,
      line,
      col,
      rule,
      severity,
      'structural',
      match,
      message,
      fix,
      syntax_error=syntax_error,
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
        _finding(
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


def _split_sentence_spans(text: str) -> list[tuple[int, int]]:
  """Splits prose text into half-open sentence character spans."""
  spans: list[tuple[int, int]] = []
  last_end = 0
  for match in _SENTENCE_SPLIT_RE.finditer(text):
    if match.group(1) == '.' and _ABBREV_END_RE.search(
        text[last_end : match.end(1)]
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


def _join_paragraph_with_span_offsets(
    doc: models.MaskedDocument, block: Sequence[int]
) -> tuple[str, list[tuple[int, models.CodeSpan]]]:
  """Joins paragraph prose lines and maps code spans to joined offsets."""
  positioned_spans: list[tuple[int, models.CodeSpan]] = []
  prose_parts: list[str] = []
  offset = 0
  for line_index in block:
    for span in doc.spans_by_line.get(line_index, ()):
      positioned_spans.append((offset + span.col - 1, span))
    prose_line = doc.prose_lines[line_index]
    prose_parts.append(prose_line)
    offset += len(prose_line) + 1
  return (' '.join(prose_parts), positioned_spans)


def _check_block_sentence_crowding(
    doc: models.MaskedDocument, block: Sequence[int], max_per_sentence: int
) -> list[models.Finding]:
  """Flags sentences inside one paragraph block with too many code spans."""
  joined, positioned_spans = _join_paragraph_with_span_offsets(doc, block)
  if len(positioned_spans) < max_per_sentence:
    return []

  findings: list[models.Finding] = []
  for sent_start, sent_end in _split_sentence_spans(joined):
    in_sentence = [
        span for pos, span in positioned_spans if sent_start <= pos < sent_end
    ]
    if len(in_sentence) >= max_per_sentence:
      first = in_sentence[0]
      findings.append(
          _finding(
              doc,
              first.line,
              first.col,
              'backtick-density',
              first.content,
              f'Sentence contains {len(in_sentence)} inline code spans '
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
        (zone & _DENSITY_SKIP)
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
          _finding(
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

  for block in mask_blocks.iter_prose_paragraphs(
      doc, skip_zones=_DENSITY_SKIP, eligible_lines=eligible_lines
  ):
    findings.extend(
        _check_block_sentence_crowding(doc, block, cfg.max_per_sentence)
    )
  return tuple(findings)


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
        _finding(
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
        _finding(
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
  lead_emoji_re = _ORG_LEAD_EMOJI_RE if doc.syntax == 'org' else _LEAD_EMOJI_RE
  emoji_skip_zones = models.LineZone.TABLE | models.NON_PROSE
  for line_index, line in enumerate(doc.prose_lines):
    if has_dollars and '$$' in line:
      if line.strip(' \t') == '$$':
        block_math_indices.append(line_index)
      else:
        for match in _INLINE_DISPLAY_MATH_RE.finditer(line):
          findings.append(
              _finding(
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
    if not (doc.zones[line_index] & emoji_skip_zones):
      if emoji_match := lead_emoji_re.match(line):
        findings.append(
            _finding(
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
        _finding(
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


def _evaluate_bold_colon_list(
    doc: models.MaskedDocument,
    items: Sequence[tuple[int, bool]],
    cfg: models.BoldColonWallConfig,
) -> models.Finding | None:
  """Evaluates one unordered list block for bold-colon wall violations."""
  if not items:
    return None
  max_run = current_run = 0
  max_start = run_start = -1
  bold_line_indices: list[int] = []
  for line_index, is_bold in items:
    if is_bold:
      bold_line_indices.append(line_index)
      if current_run == 0:
        run_start = line_index
      current_run += 1
      if current_run > max_run:
        max_run, max_start = current_run, run_start
    else:
      current_run = 0

  total_items = len(items)
  if max_run >= cfg.error_consecutive:
    return _finding(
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
    return _finding(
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
    doc: models.MaskedDocument, paragraph: Sequence[int]
) -> models.Finding | None:
  """Flags a plain prose paragraph wrapped entirely in bold formatting."""
  if not paragraph:
    return None
  first_line = doc.uncommented_lines[paragraph[0]]
  is_org = doc.syntax == 'org'
  starts_blk = (
      mask_blocks.starts_org_block(first_line)
      if is_org
      else mask_blocks.starts_block(first_line)
  )
  if starts_blk:
    return None
  last_index = paragraph[-1]
  if last_index + 1 < len(doc.zones) and (
      doc.zones[last_index + 1] & models.LineZone.SETEXT_UNDERLINE
  ):
    return None

  joined = ' '.join(doc.uncommented_lines[idx].strip() for idx in paragraph)
  markers = ('**', '__', '*') if is_org else ('**', '__')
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
      return _finding(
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
    doc: models.MaskedDocument, cfg: models.BoldColonWallConfig
) -> tuple[models.Finding, ...]:
  """Flags unordered `- **Label:**` walls and whole-paragraph bolding."""
  findings: list[models.Finding] = []
  line_count = len(doc.source_lines)
  current_list: list[tuple[int, bool]] = []
  is_org = doc.syntax == 'org'
  unordered_re = (
      mask_blocks.ORG_UNORDERED_ITEM_RE
      if is_org
      else mask_blocks.UNORDERED_ITEM_RE
  )
  bold_colon_re = _ORG_BOLD_COLON_ITEM_RE if is_org else _BOLD_COLON_ITEM_RE
  stop_blank_zones = (
      models.LineZone.TOP_METADATA
      | models.LineZone.FENCE
      | models.LineZone.NOEXPORT
      | models.LineZone.QUOTE
  )

  for line_index, line in enumerate(doc.uncommented_lines):
    if not (doc.zones[line_index] & _WALL_SKIP):
      if unordered_re.match(line):
        current_list.append((line_index, bool(bold_colon_re.match(line))))
        continue
      if not line.strip():
        lookahead = mask_blocks.next_nonblank_index(
            doc.uncommented_lines, line_index + 1
        )
        if (
            lookahead < line_count
            and not (doc.zones[lookahead] & stop_blank_zones)
            and unordered_re.match(doc.uncommented_lines[lookahead])
        ):
          continue
      elif current_list and line.startswith((' ', '\t')):
        continue
    if current_list:
      if finding := _evaluate_bold_colon_list(doc, current_list, cfg):
        findings.append(finding)
      current_list = []

  if trailing := _evaluate_bold_colon_list(doc, current_list, cfg):
    findings.append(trailing)

  if cfg.warn_whole_paragraph:
    for paragraph in mask_blocks.iter_prose_paragraphs(
        doc, skip_zones=_WALL_SKIP
    ):
      if para_finding := _evaluate_whole_paragraph_bold(doc, paragraph):
        findings.append(para_finding)
  return tuple(findings)


def _label_has_inline_code(
    doc: models.MaskedDocument,
    line_index: int,
    label_start: int,
    label_end: int,
    raw_label: str,
) -> bool:
  """Returns True if the bold label contains inline code or verbatim markup.

  Falls back to raw Org/Markdown inline-code checks after scanning
  `doc.spans_by_line` because bold markers around `=code=` or `~code~` can
  prevent Org emphasis boundaries from recording a `CodeSpan`.

  Args:
    doc: Masked document containing extracted inline code spans.
    line_index: 0-based index of the list item line.
    label_start: 0-based inclusive start offset of the label text (compared
      against 1-based `span.col`).
    label_end: 0-based exclusive end offset of the label text.
    raw_label: Raw extracted bold label substring before word splitting.

  Returns:
    True when the bold label contains inline code or Org verbatim markup.
  """
  for span in doc.spans_by_line.get(line_index, ()):
    if label_start <= span.col - 1 < label_end:
      return True
  if doc.syntax == 'org':
    return bool(_ORG_INLINE_CODE_RE.search(raw_label))
  return '`' in raw_label


def _is_singular_plural_pair(first: str, second: str) -> bool:
  """Returns True when two alpha words differ by a trivial plural suffix."""
  if not (first.isalpha() and second.isalpha()):
    return False
  short, long_word = (
      (first, second) if len(first) <= len(second) else (second, first)
  )
  if len(short) < 3:
    return False
  return (
      long_word == f'{short}s'
      or long_word == f'{short}es'
      or (short.endswith('y') and long_word == f'{short[:-1]}ies')
  )


def _body_tokens_after_colon(
    doc: models.MaskedDocument, line_index: int, body_start: int
) -> Sequence[str | None]:
  """Returns ordered lowercase prose words and None sentinels for masked spans."""
  prose_line = doc.prose_lines[line_index]
  tokens: list[tuple[int, str | None]] = [
      (word_match.start(), word_match.group(0).lower())
      for word_match in mask_blocks.WORD_RE.finditer(prose_line, body_start)
  ]
  for span in doc.spans_by_line.get(line_index, ()):
    if span.col - 1 >= body_start:
      tokens.append((span.col - 1, None))
  for col in doc.masked_token_cols_by_line.get(line_index, ()):
    if col >= body_start:
      tokens.append((col, None))
  tokens.sort(key=lambda item: item[0])
  return [token for _, token in tokens]


def _matches_label_echo(
    label_words: Sequence[str], body_tokens: Sequence[str | None]
) -> bool:
  """Returns True when opening body tokens repeat the normalized bold label."""
  if label_words and label_words[0] in _LEADING_ARTICLES:
    label_words = label_words[1:]
  if not label_words:
    return False
  if body_tokens and body_tokens[0] in _LEADING_ARTICLES:
    body_tokens = body_tokens[1:]
  if len(body_tokens) < len(label_words):
    return False
  if len(label_words) == 1:
    body_first = body_tokens[0]
    if body_first is None:
      return False
    return label_words[0] == body_first or _is_singular_plural_pair(
        label_words[0], body_first
    )
  return tuple(body_tokens[: len(label_words)]) == tuple(label_words)


def check_bold_label_echo(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags bold-colon list items whose opening prose repeats the bold label."""
  is_org = doc.syntax == 'org'
  label_re = _ORG_BOLD_LABEL_RE if is_org else _MD_BOLD_LABEL_RE
  findings: list[models.Finding] = []
  for line_index, line in enumerate(doc.uncommented_lines):
    if doc.zones[line_index] & _WALL_SKIP:
      continue
    label_match = label_re.match(line)
    if not label_match:
      continue
    label_group = 2 if is_org and label_match.group(1) is None else 1
    raw_label = label_match.group(label_group)
    label_start = label_match.start(label_group)
    label_end = label_match.end(label_group)
    if _label_has_inline_code(
        doc, line_index, label_start, label_end, raw_label
    ):
      continue
    label_words = [
        word.lower() for word in mask_blocks.WORD_RE.findall(raw_label)
    ]
    if not label_words:
      continue
    body_tokens = _body_tokens_after_colon(doc, line_index, label_match.end())
    if not _matches_label_echo(label_words, body_tokens):
      continue
    label_display = raw_label.strip()
    findings.append(
        _finding(
            doc,
            line_index + 1,
            label_start + 1,
            'bold-label-echo',
            label_display[:40],
            f'Bold bullet label "{label_display}" is repeated by the opening '
            'prose.',
            'Drop the bold label and open directly with the sentence, or use '
            'a distinct opening.',
        )
    )
  return tuple(findings)


def _is_indented_list_continuation(
    line: str, heading_re: re.Pattern[str]
) -> bool:
  """Returns True when `line` is an indented non-heading list continuation."""
  return line.startswith((' ', '\t')) and not heading_re.match(line)


def _embedded_list_block_zone(
    doc: models.MaskedDocument,
    line_index: int,
    active_embedded: models.LineZone = models.LineZone.NONE,
) -> models.LineZone:
  """Returns embedded block zone when `line_index` stays inside a list."""
  zone = doc.zones[line_index]
  embedded = zone & _NESTED_LIST_EMBEDDED_ZONES
  if not embedded or (zone & _NESTED_LIST_RESET_ZONES):
    return models.LineZone.NONE
  if embedded == active_embedded or doc.source_lines[line_index].startswith(
      (' ', '\t')
  ):
    return embedded
  return models.LineZone.NONE


def _blank_line_keeps_list(
    doc: models.MaskedDocument,
    line_index: int,
    list_item_re: re.Pattern[str],
    heading_re: re.Pattern[str],
) -> bool:
  """Returns True when a blank line sits inside an active list structure."""
  line_count = len(doc.uncommented_lines)
  lookahead = line_index + 1
  while (
      lookahead < line_count
      and not doc.uncommented_lines[lookahead].strip()
      and not (doc.zones[lookahead] & _DENSITY_SKIP)
  ):
    lookahead += 1
  if lookahead >= line_count:
    return False
  if doc.zones[lookahead] & _DENSITY_SKIP:
    return bool(_embedded_list_block_zone(doc, lookahead))
  next_line = doc.uncommented_lines[lookahead]
  return bool(list_item_re.match(next_line)) or _is_indented_list_continuation(
      next_line, heading_re
  )


def _push_list_indent(indent_stack: list[int], line: str) -> tuple[int, int]:
  """Updates `indent_stack` for a list item and returns `(leading_len, depth)`."""
  leading_len = len(line) - len(line.lstrip(' \t'))
  indent = len(line[:leading_len].expandtabs(4))
  while indent_stack and indent_stack[-1] > indent:
    indent_stack.pop()
  if not indent_stack or indent > indent_stack[-1]:
    indent_stack.append(indent)
  return (leading_len, len(indent_stack))


def check_nested_bullet_depth(
    doc: models.MaskedDocument, cfg: models.NestedListConfig
) -> tuple[models.Finding, ...]:
  """Flags list nesting deeper than `cfg.max_depth` once per deep sublist."""
  is_org = doc.syntax == 'org'
  list_item_re = (
      mask_blocks.ORG_LIST_ANY_ITEM_RE
      if is_org
      else mask_blocks.LIST_ANY_ITEM_RE
  )
  heading_re = (
      mask_blocks.ORG_HEADING_RE if is_org else mask_blocks.ATX_HEADING_RE
  )
  indent_stack: list[int] = []
  reported_deep = False
  active_embedded = models.LineZone.NONE
  findings: list[models.Finding] = []

  for line_index, line in enumerate(doc.uncommented_lines):
    if doc.zones[line_index] & _DENSITY_SKIP:
      if indent_stack and (
          embedded := _embedded_list_block_zone(
              doc, line_index, active_embedded
          )
      ):
        active_embedded = embedded
        continue
      indent_stack.clear()
      reported_deep = False
      active_embedded = models.LineZone.NONE
      continue

    active_embedded = models.LineZone.NONE
    if list_item_re.match(line):
      leading_len, depth = _push_list_indent(indent_stack, line)
      if depth > cfg.max_depth and not reported_deep:
        findings.append(
            _finding(
                doc,
                line_index + 1,
                leading_len + 1,
                'nested-bullet-depth',
                doc.source_lines[line_index].strip()[:40],
                f'List nested {depth} levels deep (max {cfg.max_depth}).',
                'Flatten deep sublists into prose, a table, or a subheading.',
                severity='warning',
            )
        )
        reported_deep = True
      elif depth <= cfg.max_depth:
        reported_deep = False
      continue

    if not line.strip():
      if indent_stack and not _blank_line_keeps_list(
          doc, line_index, list_item_re, heading_re
      ):
        indent_stack.clear()
        reported_deep = False
      continue

    if indent_stack and _is_indented_list_continuation(line, heading_re):
      continue

    indent_stack.clear()
    reported_deep = False

  return tuple(findings)


@dataclasses.dataclass(frozen=True, slots=True)
class _FootnoteIndex:
  definitions: dict[str, list[tuple[int, int]]]
  body_references: dict[str, list[tuple[int, int]]]
  all_references: dict[str, list[tuple[int, int]]]
  anonymous_inline: tuple[tuple[int, int], ...] = ()


def _extract_org_footnotes(doc: models.MaskedDocument) -> _FootnoteIndex:
  """Collects Org `[fn:...]` definitions, references, and inline footnotes."""
  definitions: dict[str, list[tuple[int, int]]] = {}
  body_references: dict[str, list[tuple[int, int]]] = {}
  all_references: dict[str, list[tuple[int, int]]] = {}
  anonymous_inline: list[tuple[int, int]] = []
  skip = (
      models.CODE_OR_FRONTMATTER
      | models.LineZone.NOEXPORT
      | models.LineZone.QUOTE
  )
  for line_index, zone in enumerate(doc.zones):
    if zone & skip:
      continue
    scan_start = 0
    if def_match := mask_blocks.ORG_FOOTNOTE_DEF_RE.match(
        doc.uncommented_lines[line_index]
    ):
      definitions.setdefault(def_match.group(1), []).append((line_index + 1, 1))
      scan_start = def_match.end()
    prose_line = doc.prose_lines[line_index]
    for token_match in _ORG_FOOTNOTE_TOKEN_RE.finditer(prose_line, scan_start):
      position = (line_index + 1, token_match.start() + 1)
      label = token_match.group(1)
      inline_named_body = token_match.group(2)
      if label is None:
        anonymous_inline.append(position)
        continue
      if inline_named_body is not None:
        definitions.setdefault(label, []).append(position)
      all_references.setdefault(label, []).append(position)
      if not (zone & models.LineZone.FOOTNOTE):
        body_references.setdefault(label, []).append(position)
  return _FootnoteIndex(
      definitions, body_references, all_references, tuple(anonymous_inline)
  )


def _extract_footnotes(doc: models.MaskedDocument) -> _FootnoteIndex:
  """Collects footnote definitions and body/all references from `doc`."""
  if doc.syntax == 'org':
    return _extract_org_footnotes(doc)
  definitions: dict[str, list[tuple[int, int]]] = {}
  body_references: dict[str, list[tuple[int, int]]] = {}
  all_references: dict[str, list[tuple[int, int]]] = {}
  skip = (
      models.CODE_OR_FRONTMATTER
      | models.LineZone.NOEXPORT
      | models.LineZone.QUOTE
  )
  for line_index, zone in enumerate(doc.zones):
    if zone & skip:
      continue
    if def_match := mask_blocks.FOOTNOTE_DEF_RE.match(
        doc.uncommented_lines[line_index]
    ):
      definitions.setdefault(def_match.group(1), []).append(
          (line_index + 1, def_match.start(1) - 1)
      )
    for ref_match in _FOOTNOTE_REF_RE.finditer(doc.prose_lines[line_index]):
      footnote_id = ref_match.group(1)
      position = (line_index + 1, ref_match.start() + 1)
      all_references.setdefault(footnote_id, []).append(position)
      if not (zone & models.LineZone.FOOTNOTE):
        body_references.setdefault(footnote_id, []).append(position)
  return _FootnoteIndex(definitions, body_references, all_references)


def _emit_footnote_findings(
    doc: models.MaskedDocument,
    entries: Iterable[tuple[str, Sequence[tuple[int, int]]]],
    *,
    is_def: bool,
    message_tmpl: str,
    fix_tmpl: str,
) -> list[models.Finding]:
  """Builds `'footnote-integrity'` findings for each `(id, positions)` item."""
  is_org = doc.syntax == 'org'
  findings: list[models.Finding] = []
  for footnote_id, positions in entries:
    ref_token = f'[fn:{footnote_id}]' if is_org else f'[^{footnote_id}]'
    def_token = ref_token if is_org else f'{ref_token}:'
    token = def_token if is_def else ref_token
    message = message_tmpl.format(token=token, ref=ref_token, defn=def_token)
    fix = fix_tmpl.format(token=token, ref=ref_token, defn=def_token)
    for line_number, column in positions:
      findings.append(
          _finding(
              doc,
              line_number,
              column,
              'footnote-integrity',
              token,
              message,
              fix,
              syntax_error=True,
          )
      )
  return findings


def check_banned_footnotes(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags all footnote references and definitions on a disallowed surface."""
  index = _extract_footnotes(doc)
  label = 'Org' if doc.syntax == 'org' else 'Markdown'
  findings = _emit_footnote_findings(
      doc,
      index.all_references.items(),
      is_def=False,
      message_tmpl=(
          f'{label} footnote reference "{{token}}" is not supported on this '
          'surface.'
      ),
      fix_tmpl='Inline the note directly or move details into a section.',
  ) + _emit_footnote_findings(
      doc,
      index.definitions.items(),
      is_def=True,
      message_tmpl=(
          f'{label} footnote definition "{{token}}" is disallowed on this '
          'surface.'
      ),
      fix_tmpl='Remove the footnote definition and inline the context.',
  )
  for line_number, column in index.anonymous_inline:
    findings.append(
        _finding(
            doc,
            line_number,
            column,
            'footnote-integrity',
            '[fn::...]',
            f'{label} inline footnote "[fn::...]" is not supported on this '
            'surface.',
            'Inline the note directly or move details into a section.',
            syntax_error=True,
        )
    )
  return tuple(findings)


def check_footnote_references(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Validates footnote uniqueness, definitions, and orphan references."""
  index = _extract_footnotes(doc)
  dup_refs = (
      (footnote_id, positions[1:])
      for footnote_id, positions in index.body_references.items()
  )
  dup_defs = (
      (footnote_id, positions[1:])
      for footnote_id, positions in index.definitions.items()
  )
  missing = (
      (footnote_id, positions)
      for footnote_id, positions in index.all_references.items()
      if footnote_id not in index.definitions
  )
  orphans = (
      (footnote_id, positions[:1])
      for footnote_id, positions in index.definitions.items()
      if footnote_id not in index.all_references
  )
  return tuple(
      _emit_footnote_findings(
          doc,
          dup_refs,
          is_def=False,
          message_tmpl='Duplicate footnote reference "{token}" in body.',
          fix_tmpl='Use a unique footnote ID or cite the point once.',
      )
      + _emit_footnote_findings(
          doc,
          dup_defs,
          is_def=True,
          message_tmpl='Duplicate footnote definition "{token}".',
          fix_tmpl='Remove or merge the duplicate footnote definition.',
      )
      + _emit_footnote_findings(
          doc,
          missing,
          is_def=False,
          message_tmpl='Footnote reference "{token}" has no definition.',
          fix_tmpl='Add a "{defn}" definition or remove the reference.',
      )
      + _emit_footnote_findings(
          doc,
          orphans,
          is_def=True,
          message_tmpl='Orphaned footnote definition "{token}" is never cited.',
          fix_tmpl='Reference "{ref}" in the document or delete it.',
      )
  )


def _check_summary_plain_text(
    doc: models.MaskedDocument, line_index: int, uncommented: str
) -> models.Finding | None:
  summary_match = _INLINE_SUMMARY_RE.search(uncommented)
  if not summary_match or not _SUMMARY_FORBIDDEN_RE.search(
      summary_match.group(1)
  ):
    return None
  return _finding(
      doc,
      line_index + 1,
      summary_match.start(1) + 1,
      'details-layer',
      summary_match.group(1)[:40],
      '<summary> must be plain text without Markdown, HTML, or entities.',
      'Use plain words inside <summary>...</summary>.',
      syntax_error=True,
  )


def _check_details_tags_and_summaries(
    doc: models.MaskedDocument,
) -> list[models.Finding]:
  """Validates `<details>`/`<summary>` blank-line spacing and plain text."""
  findings: list[models.Finding] = []
  line_count = len(doc.source_lines)

  for line_index, prose_line in enumerate(doc.prose_lines):
    if doc.zones[line_index] & models.CODE_OR_FRONTMATTER:
      continue
    uncommented = doc.uncommented_lines[line_index]
    if _DETAILS_INLINE_SUMMARY_RE.search(prose_line):
      findings.append(
          _finding(
              doc,
              line_index + 1,
              1,
              'details-layer',
              uncommented.strip()[:40],
              '<details> and <summary> must be on separate lines with a blank '
              'line between them.',
              'Put <details> and <summary> on their own lines with blanks.',
              syntax_error=True,
          )
      )
      if summary_finding := _check_summary_plain_text(
          doc, line_index, uncommented
      ):
        findings.append(summary_finding)
      continue

    stripped_prose = prose_line.strip()
    tag = ''
    if mask_blocks.DETAILS_OPEN_RE.fullmatch(stripped_prose):
      tag = '<details>'
    elif mask_blocks.DETAILS_CLOSE_RE.fullmatch(stripped_prose):
      tag = '</details>'
    elif _INLINE_SUMMARY_RE.fullmatch(stripped_prose):
      tag = '<summary>'
      if summary_finding := _check_summary_plain_text(
          doc, line_index, uncommented
      ):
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
              _finding(
                  doc,
                  line_index + 1,
                  1,
                  'details-layer',
                  uncommented.strip()[:40],
                  f'Missing blank line immediately {side} {tag}.',
                  f'Insert a blank line {side} {tag}.',
                  syntax_error=True,
              )
          )
  return findings


def _check_above_details_backtick_cap(
    doc: models.MaskedDocument, max_backticks: int
) -> list[models.Finding]:
  """Enforces per-paragraph inline code span cap above `<details>` blocks."""
  findings: list[models.Finding] = []
  for paragraph in mask_blocks.iter_prose_paragraphs(
      doc, skip_zones=_DETAILS_CAP_SKIP
  ):
    para_spans: list[models.CodeSpan] = []
    for line_index in paragraph:
      para_spans.extend(doc.spans_by_line.get(line_index, ()))
    if len(para_spans) > max_backticks:
      excess = para_spans[max_backticks]
      findings.append(
          _finding(
              doc,
              excess.line,
              excess.col,
              'details-layer',
              excess.content,
              f'Paragraph above <details> has {len(para_spans)} inline code '
              f'spans (max {max_backticks}).',
              'Use plain prose above <details> and move symbols inside.',
          )
      )
  return findings


def check_details_layer(
    doc: models.MaskedDocument, cfg: models.DetailsLayerConfig
) -> tuple[models.Finding, ...]:
  """Checks `<details>` spacing, `<summary>` plain text, and above-fold cap."""
  return tuple(
      _check_details_tags_and_summaries(doc)
      + _check_above_details_backtick_cap(
          doc, cfg.max_backticks_per_paragraph_above_details
      )
  )


def compute_doc_prose_metrics(
    doc: models.MaskedDocument,
) -> models.DocProseMetrics:
  """Computes body-prose word, code-span, and sentence-length metrics."""
  eligible_lines: set[int] = set()
  total_words = 0
  total_spans = 0
  for line_index, zone in enumerate(doc.zones):
    if zone & _DENSITY_SKIP:
      continue
    eligible_lines.add(line_index)
    total_words += len(mask_blocks.WORD_RE.findall(doc.prose_lines[line_index]))
    total_spans += len(doc.spans_by_line.get(line_index, ()))

  sentence_counts: list[int] = []
  for block in mask_blocks.iter_prose_paragraphs(
      doc, skip_zones=_DENSITY_SKIP, eligible_lines=eligible_lines
  ):
    joined, positioned_spans = _join_paragraph_with_span_offsets(doc, block)
    for sent_start, sent_end in _split_sentence_spans(joined):
      prose_words = len(
          mask_blocks.WORD_RE.findall(joined[sent_start:sent_end])
      )
      inline_spans = sum(
          1 for pos, _ in positioned_spans if sent_start <= pos < sent_end
      )
      word_count = prose_words + inline_spans
      if word_count > 0:
        sentence_counts.append(word_count)
  return models.DocProseMetrics(
      words=total_words,
      code_spans=total_spans,
      sentence_word_counts=tuple(sentence_counts),
  )


def _nearest_rank_percentile(
    sorted_values: Sequence[int], percentile: float
) -> int:
  if not sorted_values:
    return 0
  index = max(
      0,
      min(
          math.ceil(percentile * len(sorted_values)) - 1, len(sorted_values) - 1
      ),
  )
  return sorted_values[index]


def summarize_stats(
    per_doc_metrics: Sequence[models.DocProseMetrics],
    findings: Sequence[models.Finding],
) -> models.DocumentStats:
  """Aggregates per-document prose metrics and final finding counts."""
  total_words = sum(metric.words for metric in per_doc_metrics)
  total_spans = sum(metric.code_spans for metric in per_doc_metrics)
  all_sentences: list[int] = []
  for metric in per_doc_metrics:
    all_sentences.extend(metric.sentence_word_counts)
  all_sentences.sort()

  errors = sum(1 for finding in findings if finding.severity == 'error')
  warnings = sum(1 for finding in findings if finding.severity == 'warning')
  info = sum(1 for finding in findings if finding.severity == 'info')
  rate = round((total_spans / total_words) * 100.0, 2) if total_words else 0.0
  return models.DocumentStats(
      files=len(per_doc_metrics),
      words=total_words,
      code_spans=total_spans,
      backticks_per_100w=rate,
      sentences=len(all_sentences),
      sentence_words_p50=_nearest_rank_percentile(all_sentences, 0.50),
      sentence_words_p90=_nearest_rank_percentile(all_sentences, 0.90),
      errors=errors,
      warnings=warnings,
      info=info,
  )
