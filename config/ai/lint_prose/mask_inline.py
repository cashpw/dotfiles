"""Pure inline Markdown, email, and commit maskers and staged pipelines."""

import bisect
from collections.abc import Mapping, Sequence
import re
import types

from . import mask_blocks
from . import models

_HR_RE = re.compile(r'^[ \t]*([-*_])(?:[ \t]*\1){2,}[ \t]*$')
_SETEXT_RE = re.compile(r'^[ \t]*(=+|-+)[ \t]*$')
_ANGLE_AUTOLINK_RE = re.compile(r'<https?://[^>\s]+>')
_BARE_URL_RE = re.compile(r'https?://[^\s<>]+')
_TABLE_SEP_CELL_RE = re.compile(r'^:?-{1,}:?$')
_PIPE_CELL_SPLIT_RE = re.compile(r'(?<!\\)\|')
_COLON_CELL_SPLIT_RE = re.compile(r'(?<!\\):')
_TRAILING_URL_PUNCT = '.,?!:;*_~\'"\u201d\u2019'

_EMAIL_HEADER_SEP_RE = re.compile(r'^--text follows this line--[ \t]*$')
_EMAIL_HEADER_LINE_RE = re.compile(r'^([A-Za-z][A-Za-z0-9-]*):(?:[ \t].*)?$')
_EMAIL_FOLDED_LINE_RE = re.compile(r'^[ \t]+\S')
_EMAIL_KNOWN_SINGLE_HEADERS: frozenset[str] = frozenset({
    'bcc',
    'cc',
    'date',
    'fcc',
    'from',
    'gcc',
    'in-reply-to',
    'message-id',
    'references',
    'reply-to',
    'subject',
    'to',
})
_EMAIL_MML_RE = re.compile(
    r'^[ \t]*<#/?(?:secure|part|multipart|mml)\b.*>[ \t]*$', re.IGNORECASE
)
_EMAIL_QUOTE_RE = re.compile(r'^[ \t]*>.*$')


def split_table_row(
    line: str, *, allow_colon: bool = False
) -> Sequence[tuple[str, int, int]] | None:
  """Splits a GFM pipe, pipe-less-edge, or colon-continuation table row.

  Args:
    line: Raw or uncommented line text to parse.
    allow_colon: When True, also accepts `: ... :` multiline continuation rows.

  Returns:
    Sequence of `(trimmed_cell, start_col, end_col)` tuples with 0-based
    half-open column indices, or None when `line` is not a table row.
  """
  left_indent = len(line) - len(line.lstrip())
  content = line[left_indent : len(line.rstrip())]
  if not content:
    return None
  if allow_colon and content.startswith(':') and content.endswith(':'):
    delim, bounded = ':', True
  elif '|' in content:
    delim = '|'
    bounded = content.startswith('|') and content.endswith('|')
  else:
    return None

  has_lead = content.startswith(delim)
  col_offset = left_indent + (1 if has_lead else 0)
  inner = content[1 if has_lead else 0 :]
  if inner.endswith(delim):
    inner = inner[:-1]
  if not inner:
    return None

  splitter = _PIPE_CELL_SPLIT_RE if delim == '|' else _COLON_CELL_SPLIT_RE
  raw_cells = splitter.split(inner)
  if len(raw_cells) < (1 if bounded else 2):
    return None

  cells: list[tuple[str, int, int]] = []
  cursor = col_offset
  for raw_cell in raw_cells:
    lead = len(raw_cell) - len(raw_cell.lstrip())
    trimmed = raw_cell.strip()
    cells.append((trimmed, cursor + lead, cursor + lead + len(trimmed)))
    cursor += len(raw_cell) + 1
  return cells


def mask_table_dash_cells(
    prose_line: str, cells: Sequence[tuple[str, int, int]]
) -> str:
  """Masks literal `'---'` placeholder cells inside a table row to spaces."""
  dash_spans = [
      (start_col, end_col)
      for cell_text, start_col, end_col in cells
      if cell_text == '---'
  ]
  if not dash_spans:
    return prose_line
  chars = list(prose_line)
  for start_col, end_col in dash_spans:
    chars[start_col:end_col] = [' '] * (end_col - start_col)
  return ''.join(chars)


def _mask_setext_and_horizontal_rules(
    uncommented_lines: Sequence[str],
    prose_lines: list[str],
    zones: list[models.LineZone],
) -> None:
  """Marks Setext heading underlines and horizontal rules, masking prose."""
  for line_index, line in enumerate(uncommented_lines):
    if zones[line_index] & models.NON_PROSE:
      continue
    if _SETEXT_RE.match(line) and line_index > 0:
      prev_line = uncommented_lines[line_index - 1]
      is_setext_title = (
          bool(prev_line.strip())
          and not (zones[line_index - 1] & models.NON_PROSE)
          and '|' not in prev_line
          and not mask_blocks.starts_block(prev_line)
          and not mask_blocks.HTML_BLOCK_TAG_RE.match(prev_line)
      )
      if is_setext_title:
        zones[line_index] |= models.LineZone.SETEXT_UNDERLINE
        prose_lines[line_index] = ' ' * len(line)
        continue
    if _HR_RE.match(line):
      zones[line_index] |= models.LineZone.HORIZONTAL_RULE
      prose_lines[line_index] = ' ' * len(line)


def _mask_and_mark_tables(
    uncommented_lines: Sequence[str],
    prose_lines: list[str],
    zones: list[models.LineZone],
) -> None:
  """Marks GFM tables and masks separator rows and `'---'` cells in prose."""
  line_count = len(uncommented_lines)
  line_index = 1
  while line_index < line_count:
    if (zones[line_index] | zones[line_index - 1]) & models.NON_PROSE:
      line_index += 1
      continue
    sep_cells = split_table_row(uncommented_lines[line_index])
    if sep_cells is None or not all(
        _TABLE_SEP_CELL_RE.match(cell[0]) for cell in sep_cells
    ):
      line_index += 1
      continue
    header_cells = split_table_row(uncommented_lines[line_index - 1])
    if header_cells is None or len(header_cells) != len(sep_cells):
      line_index += 1
      continue

    zones[line_index - 1] |= models.LineZone.TABLE
    zones[line_index] |= models.LineZone.TABLE
    prose_lines[line_index - 1] = mask_table_dash_cells(
        prose_lines[line_index - 1], header_cells
    )
    prose_lines[line_index] = ' ' * len(uncommented_lines[line_index])

    row_index = line_index + 1
    while row_index < line_count:
      candidate = uncommented_lines[row_index]
      if (
          (zones[row_index] & models.NON_PROSE)
          or not candidate.strip()
          or mask_blocks.ATX_HEADING_RE.match(candidate)
          or mask_blocks.HTML_BLOCK_TAG_RE.match(candidate)
      ):
        break
      row_cells = split_table_row(candidate, allow_colon=True)
      if row_cells is None:
        break
      zones[row_index] |= models.LineZone.TABLE
      prose_lines[row_index] = mask_table_dash_cells(
          prose_lines[row_index], row_cells
      )
      row_index += 1
    line_index = row_index


def _scan_unescaped_to(line: str, start: int, target: str) -> int:
  pos = start
  line_len = len(line)
  while pos < line_len and line[pos] != target:
    pos += 2 if line[pos] == '\\' else 1
  return pos


def _parse_link_dest(line: str, start: int) -> tuple[int, int, int] | None:
  """Parses a Markdown inline link destination starting after `](`."""
  line_len = len(line)
  cursor = start
  while cursor < line_len and line[cursor] in (' ', '\t'):
    cursor += 1
  if cursor >= line_len:
    return None

  if line[cursor] == '<':
    angle_end = _scan_unescaped_to(line, cursor + 1, '>')
    close_paren = (
        _scan_unescaped_to(line, angle_end + 1, ')')
        if angle_end < line_len
        else line_len
    )
    return (
        (cursor + 1, angle_end, close_paren) if close_paren < line_len else None
    )

  paren_depth = 0
  url_end = -1
  scan = cursor
  while scan < line_len:
    char = line[scan]
    if char == '\\':
      scan += 2
      continue
    if char == '(':
      paren_depth += 1
    elif char == ')':
      if paren_depth == 0:
        return (cursor, scan if url_end == -1 else url_end, scan)
      paren_depth -= 1
    elif char in (' ', '\t') and paren_depth == 0 and url_end == -1:
      url_end = scan
    scan += 1
  return None


def _in_sorted_ranges(
    index: int, range_starts: Sequence[int], ranges: Sequence[tuple[int, int]]
) -> bool:
  if not ranges:
    return False
  slot = bisect.bisect_right(range_starts, index) - 1
  return slot >= 0 and index < ranges[slot][1]


def _find_matching_open_bracket(
    line_text: str,
    close_index: int,
    code_starts: Sequence[int],
    code_ranges: Sequence[tuple[int, int]],
) -> int | None:
  """Scans backward from `]` at `close_index` for its matching unescaped `[`."""
  bracket_depth = 0
  for pos in range(close_index - 1, -1, -1):
    if _in_sorted_ranges(
        pos, code_starts, code_ranges
    ) or mask_blocks.is_escaped(line_text, pos):
      continue
    char = line_text[pos]
    if char == ']':
      bracket_depth += 1
    elif char == '[':
      if bracket_depth == 0:
        return pos
      bracket_depth -= 1
  return None


def _extract_reference_link_def(
    line_text: str, line_number: int
) -> models.LinkDestination | None:
  """Parses a Markdown reference link definition line if present."""
  if ']:' not in line_text or not line_text.lstrip().startswith('['):
    return None
  ref_match = mask_blocks.LINK_DEF_RE.match(line_text)
  if not ref_match:
    return None
  raw_dest = ref_match.group(2)
  is_angle = raw_dest.startswith('<')
  url = raw_dest[1:-1] if is_angle else raw_dest
  return models.LinkDestination(
      url, line_number, ref_match.start(2) + (2 if is_angle else 1)
  )


def _extract_inline_code_spans(
    line_text: str, prose_chars: list[str], line_number: int
) -> tuple[list[tuple[int, int]], list[models.CodeSpan]]:
  """Extracts and masks unescaped inline backtick spans on one line."""
  code_ranges: list[tuple[int, int]] = []
  spans: list[models.CodeSpan] = []
  pos = 0
  line_len = len(line_text)
  while pos < line_len:
    if line_text[pos] != '`' or mask_blocks.is_escaped(line_text, pos):
      pos += 1
      continue
    inner_start, inner_end, next_pos = mask_blocks.scan_backtick_span(
        line_text, pos
    )
    if inner_end is not None:
      code_ranges.append((pos, next_pos))
      spans.append(
          models.CodeSpan(
              line_number, pos + 1, line_text[inner_start:inner_end]
          )
      )
      prose_chars[pos:next_pos] = [' '] * (next_pos - pos)
    pos = next_pos
  return (code_ranges, spans)


def _mask_inline_links(
    line_text: str,
    prose_chars: list[str],
    code_ranges: Sequence[tuple[int, int]],
    line_number: int,
) -> list[models.LinkDestination]:
  """Masks inline `[text](url)` destinations on one line."""
  if '](' not in line_text:
    return []
  dests: list[models.LinkDestination] = []
  code_starts = [start for start, _ in code_ranges]
  pos = 0
  limit = len(line_text) - 1
  while pos < limit:
    if (
        line_text[pos : pos + 2] == ']('
        and not _in_sorted_ranges(pos, code_starts, code_ranges)
        and not mask_blocks.is_escaped(line_text, pos)
        and _find_matching_open_bracket(
            line_text, pos, code_starts, code_ranges
        )
        is not None
    ):
      parsed = _parse_link_dest(line_text, pos + 2)
      if parsed is not None:
        url_start, url_end, close_paren = parsed
        if url_text := line_text[url_start:url_end].strip():
          dests.append(
              models.LinkDestination(
                  url_text, line_number, url_start + 1, is_markdown_link=True
              )
          )
        prose_chars[pos + 1 : close_paren + 1] = [' '] * (close_paren - pos)
        pos = close_paren + 1
        continue
    pos += 1
  return dests


def mask_angle_and_bare_urls(
    line_text: str, prose_chars: list[str], line_number: int
) -> Sequence[models.LinkDestination]:
  """Masks `<https://...>` angle autolinks and bare URLs on one line.

  Mutates `prose_chars` in place by replacing matched autolinks and bare URLs
  with spaces.

  Args:
    line_text: Source line text used for quick pre-checks.
    prose_chars: Mutable per-character buffer updated in place.
    line_number: 1-based line number recorded on extracted destinations.

  Returns:
    Sequence of extracted `LinkDestination` entries in source order.
  """
  if 'http://' not in line_text and 'https://' not in line_text:
    return []
  dests: list[models.LinkDestination] = []
  prose_text = ''.join(prose_chars)

  if '<' in prose_text:
    matched_angle = False
    for angle_match in _ANGLE_AUTOLINK_RE.finditer(prose_text):
      matched_angle = True
      start_idx, end_idx = angle_match.start(), angle_match.end()
      dests.append(
          models.LinkDestination(
              angle_match.group(0)[1:-1], line_number, start_idx + 2
          )
      )
      prose_chars[start_idx:end_idx] = [' '] * (end_idx - start_idx)
    if matched_angle:
      prose_text = ''.join(prose_chars)

  if 'http://' not in prose_text and 'https://' not in prose_text:
    return dests

  for url_match in _BARE_URL_RE.finditer(prose_text):
    url = url_match.group(0)
    while url and (
        url[-1] in _TRAILING_URL_PUNCT
        or (url[-1] == ')' and url.count(')') > url.count('('))
    ):
      url = url[:-1]
    if url.lower() in ('http://', 'https://'):
      continue
    start_idx = url_match.start()
    end_idx = start_idx + len(url)
    dests.append(models.LinkDestination(url, line_number, start_idx + 1))
    prose_chars[start_idx:end_idx] = [' '] * (end_idx - start_idx)
  return dests


def mask_inline_structures(
    block: models.BlockMaskedDocument,
) -> models.InlineMaskedDocument:
  """Runs Stage 3 inline masking while preserving per-line character lengths."""
  uncommented_lines = block.uncommented_lines
  zones = list(block.zones)
  prose_lines = [
      ' ' * len(line) if (zone & models.LineZone.QUOTE) else line
      for line, zone in zip(uncommented_lines, zones, strict=True)
  ]
  _mask_setext_and_horizontal_rules(uncommented_lines, prose_lines, zones)
  _mask_and_mark_tables(uncommented_lines, prose_lines, zones)

  code_spans: list[models.CodeSpan] = []
  link_dests: list[models.LinkDestination] = []
  masked_cols_by_line: dict[int, tuple[int, ...]] = {}
  for line_index, line_text in enumerate(uncommented_lines):
    if (zones[line_index] & models.NON_PROSE) or (
        (zones[line_index] & models.LineZone.TABLE)
        and not prose_lines[line_index].strip()
    ):
      continue

    line_number = line_index + 1
    # Check reference link definitions before inline backticks so titles like
    # `[foo]: https://example.com "See `HTTP 403`"` do not emit phantom spans.
    if ref_link := _extract_reference_link_def(line_text, line_number):
      link_dests.append(ref_link)
      prose_lines[line_index] = ' ' * len(line_text)
      continue

    has_backtick = '`' in line_text
    has_link_syntax = (
        '](' in line_text or 'http://' in line_text or 'https://' in line_text
    )
    if not (has_backtick or has_link_syntax):
      continue

    prose_chars = list(prose_lines[line_index])
    code_ranges: list[tuple[int, int]] = []
    if has_backtick:
      code_ranges, line_spans = _extract_inline_code_spans(
          line_text, prose_chars, line_number
      )
      code_spans.extend(line_spans)
    if has_link_syntax:
      link_dests.extend(
          _mask_inline_links(line_text, prose_chars, code_ranges, line_number)
      )
      bare_dests = mask_angle_and_bare_urls(line_text, prose_chars, line_number)
      if bare_dests:
        link_dests.extend(bare_dests)
        masked_cols_by_line[line_index] = tuple(
            sorted(dest.col - 1 for dest in bare_dests)
        )
    prose_lines[line_index] = ''.join(prose_chars)

  return models.InlineMaskedDocument(
      block=block,
      prose_lines=tuple(prose_lines),
      zones=tuple(zones),
      code_spans=tuple(code_spans),
      link_dests=tuple(link_dests),
      masked_token_cols_by_line=types.MappingProxyType(masked_cols_by_line),
  )


def index_spans_by_line(
    code_spans: Sequence[models.CodeSpan],
) -> Mapping[int, tuple[models.CodeSpan, ...]]:
  """Indexes `code_spans` into a read-only map by 0-based `line_index`."""
  grouped: dict[int, list[models.CodeSpan]] = {}
  for span in code_spans:
    grouped.setdefault(span.line - 1, []).append(span)
  return types.MappingProxyType(
      {line_index: tuple(spans) for line_index, spans in grouped.items()}
  )


def mask_markdown_with_premasked(
    source: models.SourceDocument,
    *,
    premasked_zones: Sequence[models.LineZone] | None = None,
    syntax: models.DocSyntax = 'markdown',
) -> models.MaskedDocument:
  """Runs the Markdown masking pipeline with optional pre-masked line zones.

  Args:
    source: Stage 1 source document.
    premasked_zones: Optional per-line `LineZone` bitmasks aligned with
      `source.source_lines`, or None for standard Markdown.
      `CODE_OR_FRONTMATTER` lines are pre-blanked in `uncommented_lines` and
      `prose_lines`, while `LineZone.QUOTE` lines remain in `uncommented_lines`
      for safety checks and are blanked in `prose_lines`.
    syntax: Resolved `DocSyntax` recorded on the returned `MaskedDocument`.

  Returns:
    Immutable `MaskedDocument` with length-preserving masked views.
  """
  block = mask_blocks.mask_block_structures(
      source, initial_zones=premasked_zones
  )
  inlined = mask_inline_structures(block)
  zones_with_footnotes = mask_blocks.mark_footnotes(
      source.source_lines, block.uncommented_lines, inlined.zones
  )
  final_zones = mask_blocks.mark_section_and_details_zones(
      block.uncommented_lines, inlined.prose_lines, zones_with_footnotes
  )
  return models.MaskedDocument(
      filename=source.filename,
      source_text=source.source_text,
      source_lines=source.source_lines,
      uncommented_lines=block.uncommented_lines,
      prose_lines=inlined.prose_lines,
      prose_text='\n'.join(inlined.prose_lines),
      zones=final_zones,
      suppressions=block.suppressions,
      code_spans=inlined.code_spans,
      link_dests=inlined.link_dests,
      line_starts=source.line_starts,
      spans_by_line=index_spans_by_line(inlined.code_spans),
      syntax=syntax,
      masked_token_cols_by_line=inlined.masked_token_cols_by_line,
  )


def mask_markdown(
    source_text: str, filename: str = '<stdin>'
) -> models.MaskedDocument:
  """Parses and masks a Markdown document into length-preserving views.

  Inline code spans are masked before `<details>` zone scanning so literal
  mentions like `` `<details>` `` never open a `LineZone.DETAILS` region.

  Args:
    source_text: Raw Markdown document text.
    filename: Logical filename or `'<stdin>'`.

  Returns:
    Immutable `MaskedDocument`.
  """
  source = mask_blocks.build_source_document(source_text, filename)
  return mask_markdown_with_premasked(source)


def _find_email_header_end(source_lines: Sequence[str]) -> int:
  """Returns line index right after an email header block, or 0 if absent."""
  if not source_lines:
    return 0
  first_header_name = ''
  header_count = 0
  cursor = 0
  while cursor < len(source_lines):
    line = source_lines[cursor]
    if _EMAIL_HEADER_SEP_RE.match(line):
      return cursor + 1
    if header_match := _EMAIL_HEADER_LINE_RE.match(line):
      if not first_header_name:
        first_header_name = header_match.group(1).lower()
      header_count += 1
      cursor += 1
    elif cursor > 0 and _EMAIL_FOLDED_LINE_RE.match(line):
      cursor += 1
    else:
      break
  if not header_count or (
      cursor < len(source_lines) and source_lines[cursor].strip()
  ):
    return 0
  if header_count >= 2 or first_header_name in _EMAIL_KNOWN_SINGLE_HEADERS:
    return cursor
  return 0


def mask_email(
    source_text: str, filename: str = '<stdin>'
) -> models.MaskedDocument:
  """Masks RFC 5322 headers, MML tags, quoted replies, and signatures.

  Args:
    source_text: Raw email compose buffer text.
    filename: Logical filename or `'<stdin>'`.

  Returns:
    Immutable `MaskedDocument` with `syntax='email'`.
  """
  source = mask_blocks.build_source_document(source_text, filename)
  line_count = len(source.source_lines)
  zones = [models.LineZone.NONE] * line_count

  header_end = _find_email_header_end(source.source_lines)
  for line_index in range(header_end):
    zones[line_index] |= models.LineZone.FRONTMATTER

  fence_char = ''
  fence_len = 0
  for line_index in range(header_end, line_count):
    line = source.source_lines[line_index]
    if fence_char:
      if mask_blocks.is_fence_close(line, fence_char, fence_len):
        fence_char, fence_len = '', 0
      continue
    if line == '-- ':
      for sig_index in range(line_index, line_count):
        zones[sig_index] |= models.LineZone.FRONTMATTER
      break
    if _EMAIL_MML_RE.match(line):
      zones[line_index] |= models.LineZone.FRONTMATTER
      continue
    if _EMAIL_QUOTE_RE.match(line):
      zones[line_index] |= models.LineZone.QUOTE
      continue
    if opened := mask_blocks.match_fence_open(line):
      fence_char, fence_len = opened

  return mask_markdown_with_premasked(
      source, premasked_zones=zones, syntax='email'
  )


def mask_commit(
    source_text: str, filename: str = '<stdin>'
) -> models.MaskedDocument:
  """Masks `JJ:`, single-`#` comments, and verbose diff scissor blocks.

  Args:
    source_text: Raw commit message buffer text.
    filename: Logical filename or `'<stdin>'`.

  Returns:
    Immutable `MaskedDocument` with `syntax='commit'`.
  """
  source = mask_blocks.build_source_document(source_text, filename)
  zones = [models.LineZone.NONE] * len(source.source_lines)
  for line_index in mask_blocks.commit_comment_indices(source.source_lines):
    zones[line_index] |= models.LineZone.FRONTMATTER

  return mask_markdown_with_premasked(
      source, premasked_zones=zones, syntax='commit'
  )
