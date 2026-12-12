"""Pure Org-mode masker."""

from collections.abc import Iterator, Sequence
import dataclasses
import re
import types
from typing import Literal, TypeAlias

from . import mask_blocks
from . import mask_inline
from . import models

_ORG_DRAWER_OPEN_RE = re.compile(r'^[ \t]*:([A-Za-z0-9_-]+):[ \t]*$')
_ORG_DRAWER_END_RE = re.compile(r'^[ \t]*:END:[ \t]*$', re.IGNORECASE)
_ORG_FENCE_OPEN_RE = re.compile(
    r'^[ \t]*#\+BEGIN_(SRC|EXAMPLE|COMMENT|EXPORT)(?:[ \t].*)?$',
    re.IGNORECASE,
)
_ORG_BLOCK_END_RE = re.compile(
    r'^[ \t]*#\+END_([A-Za-z0-9_-]+)[ \t]*$', re.IGNORECASE
)
_ORG_DYNBLOCK_OPEN_RE = re.compile(r'^[ \t]*#\+BEGIN:[ \t]', re.IGNORECASE)
_ORG_DYNBLOCK_END_RE = re.compile(r'^[ \t]*#\+END:[ \t]*$', re.IGNORECASE)
_ORG_QUOTE_OPEN_RE = re.compile(
    r'^[ \t]*#\+BEGIN_QUOTE(?:[ \t].*)?$', re.IGNORECASE
)
_ORG_QUOTE_END_RE = re.compile(r'^[ \t]*#\+END_QUOTE[ \t]*$', re.IGNORECASE)
_ORG_PROSE_WRAPPER_RE = re.compile(
    r'^[ \t]*#\+(?:BEGIN|END)_[A-Za-z0-9_-]+(?:[ \t].*)?$', re.IGNORECASE
)
ORG_PROSE_KEYWORD_RE = re.compile(
    r'^([ \t]*#\+(?:title|subtitle|description|caption):[ \t]*)(.*)$',
    re.IGNORECASE,
)
_ORG_KEYWORD_RE = re.compile(r'^[ \t]*#\+[A-Za-z0-9_-]+:(?:[ \t].*)?$')
_ORG_FIXED_WIDTH_RE = re.compile(r'^[ \t]*:(?:[ \t].*)?$')
_ORG_COMMENT_RE = re.compile(r'^[ \t]*#(?!\+)(?:[ \t](.*))?$')
_ORG_HR_RE = re.compile(r'^[ \t]*-{5,}[ \t]*$')
ORG_TABLE_HLINE_RE = re.compile(r'^[ \t]*\|-')
ORG_HEADING_TAGS_RE = re.compile(r'(?:^|[ \t]+):([A-Za-z0-9_@#%:]+):[ \t]*$')
ORG_TODO_PREFIX_RE = re.compile(
    r'^(?:TODO|DONE|NEXT|WAITING|HOLD|CANCELLED|SOMEDAY|PROJ|STRT|KILL|'
    r'LOOP|IDEA)[ \t]+'
)
ORG_PRIORITY_PREFIX_RE = re.compile(r'^\[#[A-Z]\][ \t]+')
_ORG_FOOTNOTES_TITLE_RE = re.compile(r'^footnotes\b')
ORG_CITE_RE = re.compile(r'\[cite(?:/[A-Za-z0-9_-]+)?:[^\]]+\]')
_ORG_FN_REF_RE = re.compile(r'\[fn:[A-Za-z0-9_-]*\]')
_ORG_INLINE_SRC_RE = re.compile(r'src_[A-Za-z0-9_+-]+(?:\[[^\]]*\])?\{[^}]*\}')

OrgInlineTokenKind: TypeAlias = Literal['code', 'link', 'cite', 'fn', 'src']
OrgSpanTokenKind: TypeAlias = Literal['code', 'cite', 'fn', 'src']

_ORG_EMPH_PRE: frozenset[str] = frozenset(' \t-({\'"[')
_ORG_EMPH_POST: frozenset[str] = frozenset(' \t-.,;:!?\')}"]')


@dataclasses.dataclass(slots=True)
class _OrgBlockPass:
  """Intermediate output from Stage 1 Org block/drawer/comment scanning."""

  uncommented: tuple[str, ...]
  prose: list[str]
  zones: list[models.LineZone]
  suppressions: tuple[models.LineSuppression, ...]
  title_lines: frozenset[int]
  description_lines: frozenset[int]
  comment_block_lines: frozenset[int]


@dataclasses.dataclass(frozen=True, slots=True)
class OrgLinkSpan:
  """Parsed half-open character spans for one Org `[[target][desc]]` link.

  Attributes:
    target_start: Inclusive 0-based start index of the link target.
    target_end: Exclusive 0-based end index of the link target.
    desc_start: Inclusive 0-based start index of the description, or None for
      bare `[[target]]` links.
    desc_end: Exclusive 0-based end index of the description, or None for bare
      `[[target]]` links.
    link_end: Exclusive 0-based end index after the closing `]]`.
  """

  target_start: int
  target_end: int
  desc_start: int | None
  desc_end: int | None
  link_end: int


@dataclasses.dataclass(frozen=True, slots=True)
class OrgSpanToken:
  """One parsed non-link Org inline token with 0-based half-open offsets.

  Attributes:
    kind: Token category (`'code'`, `'cite'`, `'fn'`, or `'src'`).
    start: Inclusive 0-based start offset on the source line.
    end: Exclusive 0-based end offset on the source line.
  """

  kind: OrgSpanTokenKind
  start: int
  end: int


@dataclasses.dataclass(frozen=True, slots=True)
class OrgLinkToken:
  """One parsed Org bracket link with 0-based half-open offsets.

  Attributes:
    start: Inclusive 0-based start offset of the opening `[[`.
    end: Exclusive 0-based end offset after the closing `]]`.
    link: Parsed target and description spans.
  """

  start: int
  end: int
  link: OrgLinkSpan

  @property
  def kind(self) -> Literal['link']:
    return 'link'


OrgInlineToken: TypeAlias = OrgSpanToken | OrgLinkToken


def _find_drawer_end(
    source_lines: Sequence[str], start_index: int
) -> int | None:
  """Returns closing `:END:` index before the next Org heading, or None."""
  for scan_index in range(start_index + 1, len(source_lines)):
    candidate = source_lines[scan_index]
    if mask_blocks.ORG_HEADING_RE.match(candidate):
      return None
    if _ORG_DRAWER_END_RE.match(candidate):
      return scan_index
  return None


def _mask_org_blocks(source_lines: Sequence[str]) -> _OrgBlockPass:
  """Masks Org drawers, blocks, keywords, fixed-width lines, and comments."""
  uncommented: list[str] = []
  prose: list[str] = []
  zones: list[models.LineZone] = []
  suppressions: list[models.LineSuppression] = []
  title_lines: set[int] = set()
  description_lines: set[int] = set()
  comment_block_lines: set[int] = set()

  active_fence_block = ''
  in_dynamic_block = False
  in_quote_block = False
  drawer_end_index = -1

  lint_disabled: frozenset[str] = frozenset()
  next_disabled: frozenset[str] = frozenset()
  vale_off = False
  keep_active = False

  for line_index, line in enumerate(source_lines):
    per_line_disabled = next_disabled
    next_disabled = frozenset()
    blank = ' ' * len(line)
    uncommented_line = blank
    prose_line = blank
    zone = models.LineZone.NONE

    if line_index <= drawer_end_index:
      zone = models.LineZone.FRONTMATTER
    elif active_fence_block:
      zone = models.LineZone.FENCE
      if active_fence_block == 'COMMENT':
        comment_block_lines.add(line_index)
      end_match = _ORG_BLOCK_END_RE.match(line)
      if end_match and end_match.group(1).upper() == active_fence_block:
        active_fence_block = ''
    elif in_dynamic_block:
      zone = models.LineZone.FENCE
      if _ORG_DYNBLOCK_END_RE.match(line):
        in_dynamic_block = False
    elif in_quote_block:
      zone = models.LineZone.QUOTE
      if _ORG_QUOTE_END_RE.match(line):
        in_quote_block = False
      else:
        uncommented_line = line
    else:
      drawer_match = _ORG_DRAWER_OPEN_RE.match(line)
      matched_drawer_end = (
          _find_drawer_end(source_lines, line_index)
          if drawer_match and drawer_match.group(1).upper() != 'END'
          else None
      )
      if matched_drawer_end is not None:
        drawer_end_index = matched_drawer_end
        zone = models.LineZone.FRONTMATTER
      elif fence_match := _ORG_FENCE_OPEN_RE.match(line):
        active_fence_block = fence_match.group(1).upper()
        zone = models.LineZone.FENCE
        if active_fence_block == 'COMMENT':
          comment_block_lines.add(line_index)
      elif _ORG_DYNBLOCK_OPEN_RE.match(line):
        in_dynamic_block = True
        zone = models.LineZone.FENCE
      elif _ORG_QUOTE_OPEN_RE.match(line):
        in_quote_block = True
        zone = models.LineZone.QUOTE
      elif _ORG_PROSE_WRAPPER_RE.match(line):
        zone = models.LineZone.FRONTMATTER
      elif kw_match := ORG_PROSE_KEYWORD_RE.match(line):
        prefix, value_text = kw_match.group(1), kw_match.group(2)
        uncommented_line = line
        prose_line = ' ' * len(prefix) + value_text
        lowered_prefix = prefix.lstrip().lower()
        if lowered_prefix.startswith(('#+title:', '#+subtitle:')):
          title_lines.add(line_index)
        elif lowered_prefix.startswith('#+description:'):
          description_lines.add(line_index)
      elif _ORG_KEYWORD_RE.match(line):
        zone = models.LineZone.FRONTMATTER
      elif _ORG_FIXED_WIDTH_RE.match(line):
        zone = models.LineZone.FENCE
      elif comment_match := _ORG_COMMENT_RE.match(line):
        comment_body = comment_match.group(1) or ''
        lint_disabled, next_disabled, vale_off, keep_active = (
            mask_blocks.apply_directive(
                comment_body,
                lint_disabled,
                next_disabled,
                vale_off,
                keep_active,
            )
        )
      else:
        uncommented_line = line
        prose_line = line

    uncommented.append(uncommented_line)
    prose.append(prose_line)
    zones.append(zone)
    effective_disabled = lint_disabled | per_line_disabled
    if keep_active:
      effective_disabled |= frozenset({'*'})
    suppressions.append(models.LineSuppression(effective_disabled, vale_off))

  return _OrgBlockPass(
      uncommented=tuple(uncommented),
      prose=prose,
      zones=zones,
      suppressions=tuple(suppressions),
      title_lines=frozenset(title_lines),
      description_lines=frozenset(description_lines),
      comment_block_lines=frozenset(comment_block_lines),
  )


def _parse_org_heading(line: str) -> tuple[int, str, str, frozenset[str]]:
  """Returns `(level, title, normalized_title, lower_tags)` for a heading."""
  match = mask_blocks.ORG_HEADING_RE.match(line)
  if not match:
    return (0, '', '', frozenset())
  level = len(match.group(1))
  title = match.group(2).strip()
  tags: frozenset[str] = frozenset()
  if tag_match := ORG_HEADING_TAGS_RE.search(title):
    tags = frozenset(
        tag.lower() for tag in tag_match.group(1).split(':') if tag
    )
    title = title[: tag_match.start()].strip()
  title = ORG_TODO_PREFIX_RE.sub('', title)
  title = ORG_PRIORITY_PREFIX_RE.sub('', title)
  normalized = mask_blocks.HEADING_NUM_PREFIX_RE.sub('', title).lower()
  return (level, title, normalized, tags)


def _mark_org_sections_and_metadata(
    source_lines: Sequence[str],
    block_pass: _OrgBlockPass,
) -> tuple[models.Heading, ...]:
  """Marks Org section, `HEADING`, `NOEXPORT`, and `TOP_METADATA` zones."""
  uncommented = block_pass.uncommented
  prose = block_pass.prose
  zones = block_pass.zones
  title_lines = block_pass.title_lines
  description_lines = block_pass.description_lines
  comment_block_lines = block_pass.comment_block_lines
  headings: list[models.Heading] = []

  in_appendix = False
  in_for_agents = False
  in_footnotes = False
  in_noexport = False
  appendix_level = 0
  agents_level = 0
  footnotes_level = 0
  noexport_level = 0
  top_state: mask_blocks.TopMetadataState = 'before_title'

  for line_index, line in enumerate(uncommented):
    zone = zones[line_index]
    if zone & (models.CODE_OR_FRONTMATTER | models.LineZone.QUOTE):
      if top_state == 'after_title' and not (
          (zone & models.LineZone.FRONTMATTER)
          or line_index in comment_block_lines
      ):
        top_state = 'done'
      elif top_state == 'in_list':
        top_state = 'done'
    elif line_index in title_lines:
      if top_state in ('before_title', 'after_title'):
        top_state = 'after_title'
    elif line_index in description_lines:
      if top_state == 'in_list':
        top_state = 'done'
    else:
      heading_level, title, normalized, tags = _parse_org_heading(line)
      if heading_level > 0:
        zones[line_index] |= models.LineZone.HEADING
        top_state = 'done'
        if in_appendix and heading_level <= appendix_level:
          in_appendix = False
        if in_for_agents and heading_level <= agents_level:
          in_for_agents = False
        if in_footnotes and heading_level <= footnotes_level:
          in_footnotes = False
        if in_noexport and heading_level <= noexport_level:
          in_noexport = False
        if 'noexport' in tags and not in_noexport:
          in_noexport = True
          noexport_level = heading_level
        if not in_noexport:
          headings.append(
              models.Heading(
                  line=line_index + 1,
                  level=heading_level,
                  text=title,
                  raw=line,
              )
          )
        if mask_blocks.APPENDIX_TITLE_RE.match(normalized) and not in_appendix:
          in_appendix = True
          appendix_level = heading_level
        if (
            mask_blocks.FOR_AGENTS_TITLE_RE.match(normalized)
            and not in_for_agents
        ):
          in_for_agents = True
          agents_level = heading_level
        if _ORG_FOOTNOTES_TITLE_RE.match(normalized) and not in_footnotes:
          in_footnotes = True
          footnotes_level = heading_level
      elif top_state in ('after_title', 'in_list'):
        top_state, is_top_meta = mask_blocks.advance_top_metadata_state(
            uncommented,
            line_index,
            top_state,
            item_re=mask_blocks.ORG_UNORDERED_ITEM_RE,
        )
        if is_top_meta:
          zones[line_index] |= models.LineZone.TOP_METADATA

    if in_appendix:
      zones[line_index] |= models.LineZone.APPENDIX
    if in_for_agents:
      zones[line_index] |= models.LineZone.FOR_AGENTS
    if in_footnotes:
      zones[line_index] |= models.LineZone.FOOTNOTE
    if in_noexport:
      zones[line_index] |= models.LineZone.NOEXPORT
      prose[line_index] = ' ' * len(source_lines[line_index])

  return tuple(headings)


def _mask_org_hr_tables_and_footnotes(
    source_lines: Sequence[str],
    uncommented: Sequence[str],
    prose: list[str],
    zones: list[models.LineZone],
) -> None:
  """Marks Org horizontal rules, tables, and standalone footnote definitions."""
  line_count = len(uncommented)

  for line_index, line in enumerate(uncommented):
    if zones[line_index] & models.NON_PROSE:
      continue
    if _ORG_HR_RE.match(line):
      zones[line_index] |= models.LineZone.HORIZONTAL_RULE
      prose[line_index] = ' ' * len(source_lines[line_index])
      continue
    if line.lstrip().startswith('|'):
      zones[line_index] |= models.LineZone.TABLE
      if ORG_TABLE_HLINE_RE.match(line):
        prose[line_index] = ' ' * len(source_lines[line_index])
      elif row_cells := mask_inline.split_table_row(line):
        prose[line_index] = mask_inline.mask_table_dash_cells(
            prose[line_index], row_cells
        )

  footnote_stop = models.NON_PROSE | models.LineZone.TABLE
  line_index = 0
  while line_index < line_count:
    if (zones[line_index] & footnote_stop) or not (
        mask_blocks.ORG_FOOTNOTE_DEF_RE.match(uncommented[line_index])
    ):
      line_index += 1
      continue
    zones[line_index] |= models.LineZone.FOOTNOTE
    cursor = line_index + 1
    while cursor < line_count:
      candidate = uncommented[cursor]
      if (
          not candidate.strip()
          or (zones[cursor] & footnote_stop)
          or mask_blocks.ORG_HEADING_RE.match(candidate)
          or mask_blocks.ORG_FOOTNOTE_DEF_RE.match(candidate)
      ):
        break
      zones[cursor] |= models.LineZone.FOOTNOTE
      cursor += 1
    line_index = cursor


def find_org_code_span_end(line: str, start: int, end_limit: int) -> int | None:
  """Returns exclusive end index of an Org `=verbatim=` or `~code~` span.

  Args:
    line: Source line text.
    start: 0-based index of the candidate opening `=` or `~` delimiter.
    end_limit: Exclusive upper bound in `line` for the closing delimiter.

  Returns:
    0-based index immediately after the closing delimiter, or None when `start`
    does not open a valid Org verbatim or code span.
  """
  delim = line[start]
  if delim not in ('=', '~'):
    return None
  if start > 0 and line[start - 1] not in _ORG_EMPH_PRE:
    return None
  if start + 2 >= end_limit:
    return None
  first_inner = line[start + 1]
  if first_inner.isspace() or first_inner == delim:
    return None

  line_len = len(line)
  search = start + 2
  while (search := line.find(delim, search, end_limit)) != -1:
    last_inner = line[search - 1]
    valid_post = (
        search + 1 == line_len
        or search + 1 == end_limit
        or line[search + 1] in _ORG_EMPH_POST
    )
    if not last_inner.isspace() and last_inner != delim and valid_post:
      return search + 1
    search += 1
  return None


def parse_org_link(line: str, start: int) -> OrgLinkSpan | None:
  """Parses an Org `[[target]]` or `[[target][desc]]` bracket link at `start`.

  Args:
    line: Source line text with `'[['` starting at `start`.
    start: 0-based index of the opening `'[['`.

  Returns:
    Parsed `OrgLinkSpan`, or None when no matching closing `']]'` exists on
    `line`.
  """
  line_len = len(line)
  target_start = start + 2
  cursor = target_start
  while cursor < line_len:
    if line[cursor] == '\\' and cursor + 1 < line_len:
      cursor += 2
      continue
    if line[cursor : cursor + 2] == ']]':
      return OrgLinkSpan(target_start, cursor, None, None, cursor + 2)
    if line[cursor : cursor + 2] == '][':
      desc_start = cursor + 2
      depth = 0
      desc_cursor = desc_start
      while desc_cursor < line_len:
        char = line[desc_cursor]
        if char == '[':
          depth += 1
        elif char == ']':
          if depth > 0:
            depth -= 1
          elif line[desc_cursor : desc_cursor + 2] == ']]':
            return OrgLinkSpan(
                target_start,
                cursor,
                desc_start,
                desc_cursor,
                desc_cursor + 2,
            )
        desc_cursor += 1
      fallback = line.find(']]', desc_start)
      if fallback != -1:
        return OrgLinkSpan(
            target_start, cursor, desc_start, fallback, fallback + 2
        )
      return None
    cursor += 1
  return None


def _iter_code_tokens(
    line: str, start: int, end_limit: int
) -> Iterator[OrgSpanToken]:
  """Yields `=code=` and `~code~` tokens inside `line[start:end_limit]`."""
  pos = start
  while pos < end_limit:
    if (
        line[pos] in ('=', '~')
        and (span_end := find_org_code_span_end(line, pos, end_limit))
        is not None
    ):
      yield OrgSpanToken('code', pos, span_end)
      pos = span_end
    else:
      pos += 1


def iter_org_inline_tokens(
    line: str, *, include_footnotes_and_src: bool = False
) -> Iterator[OrgInlineToken]:
  """Yields parsed Org inline tokens on `line` in source order.

  For bracket links with descriptions (`[[target][desc]]`), yields the `'link'`
  token followed immediately by any nested `'code'` tokens inside its
  description span.

  Args:
    line: Source line text to scan.
    include_footnotes_and_src: When True, also yields `[fn:...]` footnote
      references (`'fn'`) and inline `src_<lang>{...}` blocks (`'src'`).

  Yields:
    `OrgLinkToken` or `OrgSpanToken` objects with 0-based half-open
    `[start, end)` offsets.
  """
  has_basic = '=' in line or '~' in line or '[[' in line or '[cite' in line
  has_extra = include_footnotes_and_src and ('[fn:' in line or 'src_' in line)
  if not (has_basic or has_extra):
    return

  pos = 0
  line_len = len(line)
  while pos < line_len:
    char = line[pos]
    if char in ('=', '~'):
      if (span_end := find_org_code_span_end(line, pos, line_len)) is not None:
        yield OrgSpanToken('code', pos, span_end)
        pos = span_end
        continue
    elif line.startswith('[[', pos):
      if (parsed := parse_org_link(line, pos)) is not None:
        yield OrgLinkToken(pos, parsed.link_end, parsed)
        if parsed.desc_start is not None and parsed.desc_end is not None:
          yield from _iter_code_tokens(line, parsed.desc_start, parsed.desc_end)
        pos = parsed.link_end
        continue
    elif line.startswith('[cite', pos):
      if cite_match := ORG_CITE_RE.match(line, pos):
        yield OrgSpanToken('cite', pos, cite_match.end())
        pos = cite_match.end()
        continue
    elif include_footnotes_and_src and line.startswith('[fn:', pos):
      if fn_match := _ORG_FN_REF_RE.match(line, pos):
        yield OrgSpanToken('fn', pos, fn_match.end())
        pos = fn_match.end()
        continue
    elif (
        include_footnotes_and_src
        and line.startswith('src_', pos)
        and (pos == 0 or not (line[pos - 1].isalnum() or line[pos - 1] == '_'))
    ):
      if src_match := _ORG_INLINE_SRC_RE.match(line, pos):
        yield OrgSpanToken('src', pos, src_match.end())
        pos = src_match.end()
        continue
    pos += 1


def _mask_org_inline_line(
    line_text: str, line_number: int
) -> tuple[
    str, list[models.CodeSpan], list[models.LinkDestination], tuple[int, ...]
]:
  """Masks Org inline code, bracket links, citations, and bare URLs."""
  has_inline = (
      '=' in line_text
      or '~' in line_text
      or '[[' in line_text
      or '[cite' in line_text
      or 'http://' in line_text
      or 'https://' in line_text
  )
  if not has_inline:
    return (line_text, [], [], ())

  prose_chars = list(line_text)
  spans: list[models.CodeSpan] = []
  dests: list[models.LinkDestination] = []
  masked_cols: list[int] = []

  for token in iter_org_inline_tokens(line_text):
    if token.kind == 'code':
      spans.append(
          models.CodeSpan(
              line_number,
              token.start + 1,
              line_text[token.start + 1 : token.end - 1],
          )
      )
      prose_chars[token.start : token.end] = [' '] * (token.end - token.start)
    elif isinstance(token, OrgLinkToken):
      parsed = token.link
      if target_text := line_text[
          parsed.target_start : parsed.target_end
      ].strip():
        dests.append(
            models.LinkDestination(
                target_text,
                line_number,
                parsed.target_start + 1,
                is_markdown_link=False,
            )
        )
      if parsed.desc_start is None or parsed.desc_end is None:
        prose_chars[token.start : token.end] = [' '] * (token.end - token.start)
        masked_cols.append(token.start)
      else:
        prose_chars[token.start : parsed.desc_start] = [' '] * (
            parsed.desc_start - token.start
        )
        prose_chars[parsed.desc_end : token.end] = [' '] * (
            token.end - parsed.desc_end
        )
    elif token.kind == 'cite':
      prose_chars[token.start : token.end] = [' '] * (token.end - token.start)
      masked_cols.append(token.start)

  bare_dests = mask_inline.mask_angle_and_bare_urls(
      line_text, prose_chars, line_number
  )
  if bare_dests:
    dests.extend(bare_dests)
    masked_cols.extend(dest.col - 1 for dest in bare_dests)
    if len(dests) > 1:
      dests.sort(key=lambda dest: dest.col)
  if len(masked_cols) > 1:
    masked_cols.sort()
  return (''.join(prose_chars), spans, dests, tuple(masked_cols))


def mask_org(
    source_text: str, filename: str = '<stdin>'
) -> models.MaskedDocument:
  """Parses and masks an Org-mode document into length-preserving views.

  Args:
    source_text: Raw Org-mode document text.
    filename: Logical filename or `'<stdin>'`.

  Returns:
    Immutable `MaskedDocument` with `syntax='org'`.
  """
  source = mask_blocks.build_source_document(source_text, filename)
  block_pass = _mask_org_blocks(source.source_lines)
  headings = _mark_org_sections_and_metadata(source.source_lines, block_pass)
  _mask_org_hr_tables_and_footnotes(
      source.source_lines,
      block_pass.uncommented,
      block_pass.prose,
      block_pass.zones,
  )
  mask_blocks.mark_list_items(
      source.source_lines,
      block_pass.uncommented,
      block_pass.zones,
      item_re=mask_blocks.ORG_LIST_ANY_ITEM_RE,
      extra_boundary_res=(
          mask_blocks.ORG_FOOTNOTE_DEF_RE,
          ORG_PROSE_KEYWORD_RE,
      ),
  )

  code_spans: list[models.CodeSpan] = []
  link_dests: list[models.LinkDestination] = []
  masked_cols_by_line: dict[int, tuple[int, ...]] = {}
  for line_index, prose_line in enumerate(block_pass.prose):
    if (
        block_pass.zones[line_index] & models.NON_PROSE
    ) or not prose_line.strip():
      continue
    masked_line, line_spans, line_dests, line_masked_cols = (
        _mask_org_inline_line(prose_line, line_index + 1)
    )
    block_pass.prose[line_index] = masked_line
    code_spans.extend(line_spans)
    link_dests.extend(line_dests)
    if line_masked_cols:
      masked_cols_by_line[line_index] = line_masked_cols

  prose_tuple = tuple(block_pass.prose)
  spans_tuple = tuple(code_spans)
  return models.MaskedDocument(
      filename=filename,
      source_text=source_text,
      source_lines=source.source_lines,
      uncommented_lines=block_pass.uncommented,
      prose_lines=prose_tuple,
      prose_text='\n'.join(prose_tuple),
      zones=tuple(block_pass.zones),
      suppressions=block_pass.suppressions,
      code_spans=spans_tuple,
      link_dests=tuple(link_dests),
      line_starts=source.line_starts,
      spans_by_line=mask_inline.index_spans_by_line(spans_tuple),
      syntax='org',
      masked_token_cols_by_line=types.MappingProxyType(masked_cols_by_line),
      headings=headings,
  )
