"""Pure document-structure checks (lists, footnotes, and `<details>` layers)."""

import bisect
from collections.abc import Iterable, Mapping, Sequence
import dataclasses
import re
import types

from . import mask_blocks
from . import models
from . import prose_ir

_WALL_SKIP = (
    models.NON_PROSE
    | models.LineZone.TABLE
    | models.LineZone.FOOTNOTE
    | models.LineZone.TOP_METADATA
)
_LIST_LEAD_SKIP = (
    _WALL_SKIP | models.LineZone.APPENDIX | models.LineZone.FOR_AGENTS
)
_LIST_COUNT_WORDS: Mapping[str, int] = types.MappingProxyType({
    'two': 2,
    'three': 3,
    'four': 4,
    'five': 5,
    'six': 6,
    'seven': 7,
    'eight': 8,
    'nine': 9,
    'ten': 10,
    'eleven': 11,
    'twelve': 12,
    '2': 2,
    '3': 3,
    '4': 4,
    '5': 5,
    '6': 6,
    '7': 7,
    '8': 8,
    '9': 9,
    '10': 10,
    '11': 11,
    '12': 12,
})
_LIST_COUNT_TOKEN_RE = re.compile(
    r'(?<![-\w.~$#])'
    r'(two|three|four|five|six|seven|eight|nine|ten|eleven|twelve|'
    r'1[0-2]|[2-9])'
    r'(?![-\w.%+])',
    re.IGNORECASE,
)
_LIST_COUNT_PREFIX_EXCLUDE_RE = re.compile(
    r'\b(?:at\s+least|at\s+most|up\s+to|more\s+than|fewer\s+than|'
    r'less\s+than|over|under|about|around|roughly|nearly|approximately|'
    r'between|from|top|first|last|next|every|stage|phase|part|step|tier|'
    r'option|level|round|wave|milestone|chapter|section|figure|table|'
    r'appendix|version|priority|http|p)\s+$',
    re.IGNORECASE,
)
_LIST_COUNT_SUFFIX_EXCLUDE_RE = re.compile(
    r'^\s*(?:'
    r'(?:ms|s|sec|secs|second|seconds|min|mins|minute|minutes|hr|hrs|hour|'
    r'hours|day|days|week|weeks|month|months|year|years|km|m|cm|mm|mi|ft|'
    r'px|pt|kb|mb|gb|tb|hz|khz|mhz|ghz|qps|rps|fps|percent|pct|times|x)\b|'
    r'(?:or|to|and)\s+(?:two|three|four|five|six|seven|eight|nine|ten|'
    r'eleven|twelve|\d+)\b)',
    re.IGNORECASE,
)
_DETAILS_CAP_SKIP = (
    models.NON_PROSE | models.LineZone.TABLE | models.LineZone.DETAILS
)
_NESTED_LIST_EMBEDDED_ZONES = (
    models.LineZone.FENCE | models.LineZone.TABLE | models.LineZone.QUOTE
)
_NESTED_LIST_RESET_ZONES = (
    prose_ir.DENSITY_SKIP_ZONES & ~_NESTED_LIST_EMBEDDED_ZONES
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
    return models.structural_finding(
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
    return models.structural_finding(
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
  """Flags a plain body-prose paragraph wrapped entirely in bold formatting.

  Args:
    doc: Masked document containing `paragraph`.
    paragraph: 0-based line indices of one body-prose paragraph.

  Returns:
    A `bold-colon-wall` warning on the paragraph's first line, or None when
    the paragraph is not wrapped in one bold marker pair around 3+ words.
  """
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


def check_bold_colon_wall(
    doc: models.MaskedDocument, cfg: models.BoldColonWallConfig
) -> tuple[models.Finding, ...]:
  """Flags unordered `- **Label:**` bullet walls and whole-bold paragraphs.

  Args:
    doc: Masked document to scan.
    cfg: Bold-colon wall thresholds. When `cfg.warn_whole_paragraph` is True,
      body-prose paragraphs wrapped entirely in bold also warn.

  Returns:
    List-wall findings in source order, followed by whole-paragraph warnings.
  """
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
    for paragraph in prose_ir.iter_body_paragraphs(doc):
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
  """Returns ordered lowercase prose words, with None for masked spans."""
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
        models.structural_finding(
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


def _leading_indent(line: str) -> int:
  """Returns the tab-expanded leading indentation width of `line`."""
  leading_len = len(line) - len(line.lstrip(' \t'))
  return len(line[:leading_len].expandtabs(4))


def _count_top_level_list_items(
    doc: models.MaskedDocument,
    start_index: int,
    list_item_re: re.Pattern[str],
    heading_re: re.Pattern[str],
) -> int:
  """Counts top-level items in the list block beginning at `start_index`."""
  line_count = len(doc.uncommented_lines)
  base_indent = _leading_indent(doc.uncommented_lines[start_index])
  item_count = 0
  active_embedded = models.LineZone.NONE

  for line_index in range(start_index, line_count):
    line = doc.uncommented_lines[line_index]
    if doc.zones[line_index] & prose_ir.DENSITY_SKIP_ZONES:
      if embedded := _embedded_list_block_zone(
          doc, line_index, active_embedded
      ):
        active_embedded = embedded
        continue
      break

    active_embedded = models.LineZone.NONE
    if list_item_re.match(line):
      indent = _leading_indent(line)
      if indent < base_indent:
        break
      if indent == base_indent:
        item_count += 1
      continue

    if not line.strip():
      if _blank_line_keeps_list(doc, line_index, list_item_re, heading_re):
        continue
      break

    if _is_indented_list_continuation(line, heading_re):
      continue
    break

  return item_count


def _join_sentence_slice(
    doc: models.MaskedDocument,
    paragraph: Sequence[int],
    start_line: int,
    start_col: int,
) -> tuple[str, list[tuple[int, int, int]]]:
  """Joins `paragraph` prose from 1-based `(start_line, start_col)` onward."""
  start_index = start_line - 1
  segments: list[tuple[int, int, int]] = []
  parts: list[str] = []
  offset = 0
  for line_index in paragraph:
    if line_index < start_index:
      continue
    col_offset = start_col - 1 if line_index == start_index else 0
    piece = doc.prose_lines[line_index][col_offset:]
    segments.append((offset, line_index, col_offset))
    parts.append(piece)
    offset += len(piece) + 1
  return (' '.join(parts), segments)


def _find_matching_list_count_token(
    sentence_text: str, item_count: int
) -> tuple[int, str] | None:
  """Returns `(offset, token)` for the last count token matching `item_count`."""
  matched: tuple[int, str] | None = None
  for token_match in _LIST_COUNT_TOKEN_RE.finditer(sentence_text):
    token = token_match.group(1)
    if _LIST_COUNT_WORDS.get(token.lower()) != item_count:
      continue
    if _LIST_COUNT_PREFIX_EXCLUDE_RE.search(
        sentence_text[: token_match.start()]
    ):
      continue
    if _LIST_COUNT_SUFFIX_EXCLUDE_RE.search(sentence_text[token_match.end() :]):
      continue
    matched = (token_match.start(1), token)
  return matched


def check_list_lead_count(
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Flags colon lead-ins that state the exact count of the following list."""
  is_org = doc.syntax == 'org'
  list_item_re = (
      mask_blocks.ORG_LIST_ANY_ITEM_RE
      if is_org
      else mask_blocks.LIST_ANY_ITEM_RE
  )
  heading_re = (
      mask_blocks.ORG_HEADING_RE if is_org else mask_blocks.ATX_HEADING_RE
  )
  line_count = len(doc.uncommented_lines)
  findings: list[models.Finding] = []

  for paragraph in prose_ir.iter_body_paragraphs(
      doc, skip_zones=_LIST_LEAD_SKIP
  ):
    last_line_index = paragraph[-1]
    if not doc.prose_lines[last_line_index].rstrip().endswith(':'):
      continue
    next_idx = mask_blocks.next_nonblank_index(
        doc.uncommented_lines, last_line_index + 1
    )
    if (
        next_idx >= line_count
        or (doc.zones[next_idx] & _LIST_LEAD_SKIP)
        or not list_item_re.match(doc.uncommented_lines[next_idx])
    ):
      continue
    item_count = _count_top_level_list_items(
        doc, next_idx, list_item_re, heading_re
    )
    if item_count < 2:
      continue
    sentences = list(prose_ir.iter_sentences(doc, paragraph))
    if not sentences:
      continue
    last_sentence = sentences[-1]
    sentence_text, segments = _join_sentence_slice(
        doc, paragraph, last_sentence.line, last_sentence.col
    )
    hit = _find_matching_list_count_token(sentence_text, item_count)
    if hit is None:
      continue
    offset, token = hit
    seg_starts = [seg_start for seg_start, _, _ in segments]
    slot = max(
        0, min(bisect.bisect_right(seg_starts, offset) - 1, len(segments) - 1)
    )
    seg_start, line_index, col_offset = segments[slot]
    col = col_offset + (offset - seg_start) + 1
    findings.append(
        models.structural_finding(
            doc,
            line_index + 1,
            col,
            'list-lead-count',
            token,
            f'Lead-in repeats the list count ("{token}") ahead of a '
            f'{item_count}-item list.',
            'Drop the count from the lead-in and let the list speak for '
            'itself.',
            severity='warning',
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
      and not (doc.zones[lookahead] & prose_ir.DENSITY_SKIP_ZONES)
  ):
    lookahead += 1
  if lookahead >= line_count:
    return False
  if doc.zones[lookahead] & prose_ir.DENSITY_SKIP_ZONES:
    return bool(_embedded_list_block_zone(doc, lookahead))
  next_line = doc.uncommented_lines[lookahead]
  return bool(list_item_re.match(next_line)) or _is_indented_list_continuation(
      next_line, heading_re
  )


def _push_list_indent(indent_stack: list[int], line: str) -> tuple[int, int]:
  """Updates `indent_stack` for a list item; returns `(leading_len, depth)`."""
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
    if doc.zones[line_index] & prose_ir.DENSITY_SKIP_ZONES:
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
            models.structural_finding(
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
          models.structural_finding(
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
        models.structural_finding(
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
  return models.structural_finding(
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
          models.structural_finding(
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
              models.structural_finding(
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
  for paragraph in prose_ir.iter_prose_blocks(
      doc, skip_zones=_DETAILS_CAP_SKIP
  ):
    para_spans: list[models.CodeSpan] = []
    for line_index in paragraph:
      para_spans.extend(doc.spans_by_line.get(line_index, ()))
    if len(para_spans) > max_backticks:
      excess = para_spans[max_backticks]
      findings.append(
          models.structural_finding(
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
