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
_LINE_NUM_ITEM_RE = re.compile(r'\d+(?:\s*[-\u2013]\s*\d+)?')
_LINE_REF_RE = re.compile(
    r'(?:'
    r'\b(?i:lines?)\s+(\d+(?:\s*[-\u2013]\s*\d+)?'
    r'(?:\s*,\s*(?:and\s+)?\d+(?:\s*[-\u2013]\s*\d+)?|'
    r'\s+and\s+\d+(?:\s*[-\u2013]\s*\d+)?)*)\b'
    r'|#L\d+(?:[-\u2013]L?\d+)?\b'
    r'|(?<![/\w])L\d+[-\u2013]L?\d+\b'
    r'|(?<![/\w])L\d{2,}\b'
    r')'
)
_SEMICOLON_RE = re.compile(r';')
_SHORT_PROSE_RULE = 'short-prose-limits'
_UNIQUE_BACKTICKS_FIX = (
    'Describe roles in plain English and drop extra names instead of moving '
    'them to a table, footnote, or <details> block.'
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
  """Finds a decorative emoji at the start of a heading's title text.

  Args:
    heading: Parsed heading whose numbering prefix is ignored.
    prose_line: Masked prose view of the heading line.

  Returns:
    `(col, emoji)` with a 1-based column into the raw heading line, or None
    when the title has no leading emoji or the emoji is masked out of prose.
  """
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
    leading_emoji: tuple[int, str] | None = None
    if (heading := headings_by_line.get(line_index)) is not None:
      leading_emoji = _heading_leading_emoji(heading, line)
    elif zone & models.LineZone.LIST_ITEM:
      if emoji_match := list_emoji_re.match(line):
        leading_emoji = (emoji_match.start(1) + 1, emoji_match.group(1))
    if leading_emoji is not None:
      col, emoji = leading_emoji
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
            'Refer to concepts by plain role names and move symbol lists '
            'to a table, footnote, or appendix.'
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


def _threshold_severity(
    count: int, warn: int | None, error: int | None
) -> tuple[models.Severity, str] | None:
  """Returns `(severity, limit_label)` when `count` exceeds a threshold."""
  if error is not None and count > error:
    return ('error', f'max {error}')
  if warn is not None and count > warn:
    return ('warning', f'warn >{warn}')
  return None


def _find_pattern_matches(
    lines: Sequence[tuple[int, str]], pattern: re.Pattern[str]
) -> list[tuple[int, int, str]]:
  """Returns 1-based `(line, col, text)` matches for `pattern` across lines."""
  matches: list[tuple[int, int, str]] = []
  for line_index, text in lines:
    for match in pattern.finditer(text):
      matches.append((line_index + 1, match.start() + 1, match.group(0)))
  return matches


def _count_line_refs(
    lines: Sequence[tuple[int, str]],
) -> tuple[int, tuple[int, int] | None]:
  """Returns `(count, first_line_col)` for inline line references."""
  count = 0
  first_pos: tuple[int, int] | None = None
  for line_index, text in lines:
    for match in _LINE_REF_RE.finditer(text):
      if first_pos is None:
        first_pos = (line_index + 1, match.start() + 1)
      if match.group(1) is not None:
        count += len(_LINE_NUM_ITEM_RE.findall(match.group(1)))
      else:
        count += 1
  return (count, first_pos)


def _count_parentheticals(
    lines: Sequence[tuple[int, str]],
    uncommented_lines: Sequence[str],
) -> list[tuple[int, int]]:
  """Returns 1-based `(line, col)` starts of non-empty top-level `(...)`."""
  starts: list[tuple[int, int]] = []
  depth = 0
  open_pos: tuple[int, int] | None = None
  has_content = False
  prev_line_index: int | None = None
  for line_index, text in lines:
    raw_line = uncommented_lines[line_index]
    if (prev_line_index is not None and line_index != prev_line_index + 1) or (
        not text.strip() and not raw_line.strip()
    ):
      depth = 0
      open_pos = None
      has_content = False
    prev_line_index = line_index
    for col_index, char in enumerate(text):
      if char == '(':
        if depth == 0:
          if col_index > 0 and not (
              text[col_index - 1].isspace() or text[col_index - 1] in '([{"\''
          ):
            continue
          open_pos = (line_index + 1, col_index + 1)
          has_content = False
        depth += 1
      elif char == ')' and depth > 0:
        depth -= 1
        if depth == 0:
          if has_content and open_pos is not None:
            starts.append(open_pos)
          open_pos = None
          has_content = False
      elif depth > 0 and (
          not char.isspace() or not raw_line[col_index].isspace()
      ):
        has_content = True
  return starts


def check_short_prose_limits(
    doc: models.MaskedDocument, cfg: models.ShortProseLimitsConfig
) -> tuple[models.Finding, ...]:
  """Checks concise short-prose bounds (words, sentences, clauses, spans)."""
  eligible_indices: set[int] = set()
  eligible_lines: list[tuple[int, str]] = []
  total_words = 0
  unique_spans: dict[str, models.CodeSpan] = {}
  first_anchor: tuple[int, int] | None = None

  for line_index, zone in enumerate(doc.zones):
    disabled = doc.suppressions[line_index].disabled_rules
    if (
        (zone & prose_ir.DENSITY_SKIP_ZONES)
        or '*' in disabled
        or _SHORT_PROSE_RULE in disabled
    ):
      continue
    eligible_indices.add(line_index)
    prose_line = doc.prose_lines[line_index]
    eligible_lines.append((line_index, prose_line))
    line_spans = doc.spans_by_line.get(line_index, ())
    if first_anchor is None and (prose_line.strip() or line_spans):
      stripped = prose_line.lstrip()
      prose_col = (len(prose_line) - len(stripped) + 1) if stripped else 0
      span_col = line_spans[0].col if line_spans else 0
      if prose_col and span_col:
        first_anchor = (line_index + 1, min(prose_col, span_col))
      else:
        first_anchor = (line_index + 1, prose_col or span_col or 1)
    total_words += len(mask_blocks.WORD_RE.findall(prose_line)) + len(
        line_spans
    )
    for span in line_spans:
      if token := span.content.strip():
        unique_spans.setdefault(token, span)

  if not eligible_lines:
    return ()

  anchor_line, anchor_col = first_anchor or (eligible_lines[0][0] + 1, 1)
  findings: list[models.Finding] = []

  if hit := _threshold_severity(total_words, cfg.warn_words, cfg.error_words):
    severity, limit = hit
    findings.append(
        models.structural_finding(
            doc,
            anchor_line,
            anchor_col,
            _SHORT_PROSE_RULE,
            f'{total_words} words',
            f'Comment has {total_words} words ({limit}).',
            'Trim extra clauses and keep the comment to 1-2 short sentences.',
            severity=severity,
        )
    )

  sentences: list[prose_ir.ProseSentence] = []
  for block in prose_ir.iter_prose_blocks(
      doc,
      skip_zones=prose_ir.DENSITY_SKIP_ZONES,
      eligible_lines=eligible_indices,
  ):
    sentences.extend(prose_ir.iter_sentences(doc, block))

  if hit := _threshold_severity(
      len(sentences), cfg.warn_sentences, cfg.error_sentences
  ):
    severity, limit = hit
    threshold = (
        cfg.error_sentences
        if severity == 'error' and cfg.error_sentences is not None
        else (cfg.warn_sentences or 0)
    )
    target = sentences[min(threshold, len(sentences) - 1)]
    findings.append(
        models.structural_finding(
            doc,
            target.line,
            target.col,
            _SHORT_PROSE_RULE,
            f'{len(sentences)} sentences',
            f'Comment has {len(sentences)} sentences ({limit}).',
            'Keep the comment to 1-2 short, plain-English sentences.',
            severity=severity,
        )
    )

  for sentence in sentences:
    if hit := _threshold_severity(
        sentence.word_count,
        cfg.warn_words_per_sentence,
        cfg.error_words_per_sentence,
    ):
      severity, limit = hit
      findings.append(
          models.structural_finding(
              doc,
              sentence.line,
              sentence.col,
              _SHORT_PROSE_RULE,
              f'{sentence.word_count} words',
              f'Sentence has {sentence.word_count} words ({limit}).',
              'Split this into shorter sentences or cut extra clauses so it '
              'stays easy to skim.',
              severity=severity,
          )
      )

  if cfg.warn_backtick_lead and sentences:
    first_sentence = sentences[0]
    if first_sentence.code_spans:
      lead_span = first_sentence.code_spans[0]
      if (
          lead_span.line == first_sentence.line
          and lead_span.col == first_sentence.col
      ):
        findings.append(
            models.structural_finding(
                doc,
                lead_span.line,
                lead_span.col,
                _SHORT_PROSE_RULE,
                lead_span.content,
                'First sentence starts with a backticked identifier.',
                'Start with a plain-English subject describing the behavior.',
                severity='warning',
            )
        )

  if hit := _threshold_severity(
      len(unique_spans),
      cfg.warn_unique_backticks,
      cfg.error_unique_backticks,
  ):
    severity, limit = hit
    first_span = next(iter(unique_spans.values()))
    findings.append(
        models.structural_finding(
            doc,
            first_span.line,
            first_span.col,
            _SHORT_PROSE_RULE,
            f'{len(unique_spans)} spans',
            f'Comment has {len(unique_spans)} unique inline code spans '
            f'({limit}).',
            _UNIQUE_BACKTICKS_FIX,
            severity=severity,
        )
    )

  if cfg.warn_line_refs is not None or cfg.error_line_refs is not None:
    line_ref_count, first_ref = _count_line_refs(eligible_lines)
    if (
        hit := _threshold_severity(
            line_ref_count, cfg.warn_line_refs, cfg.error_line_refs
        )
    ) and first_ref is not None:
      severity, limit = hit
      ref_line, ref_col = first_ref
      findings.append(
          models.structural_finding(
              doc,
              ref_line,
              ref_col,
              _SHORT_PROSE_RULE,
              f'{line_ref_count} line refs',
              f'Comment has {line_ref_count} inline line references ({limit}).',
              'Anchor on the first occurrence and note that it repeats '
              'instead of listing line numbers.',
              severity=severity,
          )
      )

  if cfg.warn_semicolons is not None or cfg.error_semicolons is not None:
    semicolon_matches = _find_pattern_matches(eligible_lines, _SEMICOLON_RE)
    if hit := _threshold_severity(
        len(semicolon_matches), cfg.warn_semicolons, cfg.error_semicolons
    ):
      severity, limit = hit
      semi_line, semi_col, _ = semicolon_matches[0]
      findings.append(
          models.structural_finding(
              doc,
              semi_line,
              semi_col,
              _SHORT_PROSE_RULE,
              ';',
              f'Comment has {len(semicolon_matches)} semicolons ({limit}).',
              'Cut semicolon-chained clauses instead of stuffing one sentence.',
              severity=severity,
          )
      )

  if (
      cfg.warn_parentheticals is not None
      or cfg.error_parentheticals is not None
  ):
    paren_positions = _count_parentheticals(
        eligible_lines, doc.uncommented_lines
    )
    if hit := _threshold_severity(
        len(paren_positions), cfg.warn_parentheticals, cfg.error_parentheticals
    ):
      severity, limit = hit
      paren_line, paren_col = paren_positions[0]
      findings.append(
          models.structural_finding(
              doc,
              paren_line,
              paren_col,
              _SHORT_PROSE_RULE,
              f'{len(paren_positions)} parentheticals',
              f'Comment has {len(paren_positions)} parentheticals ({limit}).',
              'Cut stacked parenthetical caveats rather than nesting asides.',
              severity=severity,
          )
      )

  if cfg.warn_bare_urls:
    for dest in doc.link_dests:
      if not dest.is_bare or (dest.line - 1) not in eligible_indices:
        continue
      findings.append(
          models.structural_finding(
              doc,
              dest.line,
              dest.col,
              'bare-url',
              dest.url,
              'Avoid bare URLs in prose.',
              'Wrap the URL in descriptive Markdown link text '
              '(for example, [the style guide](url)).',
              severity='warning',
          )
      )

  for pattern_limit in cfg.pattern_counts:
    matches = _find_pattern_matches(eligible_lines, pattern_limit.regex)
    if hit := _threshold_severity(
        len(matches), pattern_limit.warn, pattern_limit.error
    ):
      severity, limit = hit
      match_line, match_col, first_token = matches[0]
      findings.append(
          models.structural_finding(
              doc,
              match_line,
              match_col,
              pattern_limit.rule,
              first_token,
              pattern_limit.message.format(count=len(matches), limit=limit),
              pattern_limit.fix,
              severity=severity,
          )
      )

  return tuple(findings)
