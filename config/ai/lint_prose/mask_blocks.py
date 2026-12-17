"""Pure block-level Markdown parsers, zone scanners, and shared structure."""

from collections.abc import Iterator, MutableSequence, Sequence
import re
from typing import Literal, TypeAlias

from . import models

TopMetadataState: TypeAlias = Literal[
    'before_title', 'after_title', 'in_list', 'done'
]

# Shared Markdown structure regexes reused across maskers and rule modules.
ATX_HEADING_RE = re.compile(r'^[ \t]*(#{1,6})[ \t]+(.+?)(?:[ \t]+#+[ \t]*)?$')
FOOTNOTE_DEF_RE = re.compile(r'^[ \t]{0,3}\[\^([A-Za-z0-9_-]+)\]:(.*)$')
LINK_DEF_RE = re.compile(
    r'^[ \t]{0,3}\[(?!\^)([^\]]+)\]:[ \t]*'
    r'(<[^<>]+>|[A-Za-z][A-Za-z0-9+.-]*:\S+|#\S+|/\S*|\S+/\S*|'
    r'[^\s./][^\s/]*\.[A-Za-z][A-Za-z0-9]{0,7}(?:#\S+)?)'
    r'(?:[ \t]+(?:"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'|'
    r'\((?:\\.|[^()\\])*\)))?[ \t]*$'
)
HTML_BLOCK_TAG_RE = re.compile(
    r'^[ \t]*</?(?:details|summary)\b', re.IGNORECASE
)
UNORDERED_ITEM_RE = re.compile(r'^([ \t]*)([-*+])[ \t]+(.*)$')
LIST_ANY_ITEM_RE = re.compile(r'^([ \t]*)(?:[-*+]|\d+[.)])[ \t]+(.*)$')
DETAILS_OPEN_RE = re.compile(r'<details(?:\s+[^>]*)?>', re.IGNORECASE)
DETAILS_CLOSE_RE = re.compile(r'</details\s*>', re.IGNORECASE)
WORD_RE = re.compile(r"[A-Za-z0-9]+(?:[-'][A-Za-z0-9]+)*")
FOOTER_TAG_RE = re.compile(r'^[A-Z][A-Z0-9_]*=.*$')

# Shared Org-mode and commit-message structure regexes.
ORG_HEADING_RE = re.compile(r'^(\*+)[ \t]+(.+?)[ \t]*$')
ORG_UNORDERED_ITEM_RE = re.compile(
    r'^(?:([ \t]*)([-+])|([ \t]+)(\*))[ \t]+(.*)$'
)
ORG_LIST_ANY_ITEM_RE = re.compile(
    r'^(?:[ \t]*(?:[-+]|\d+[.)])|[ \t]+\*)[ \t]+(.*)$'
)
ORG_FOOTNOTE_DEF_RE = re.compile(r'^\[fn:([A-Za-z0-9_-]+)\](?:[ \t]+|$)')
COMMIT_JJ_COMMENT_RE = re.compile(r'^JJ:(?:[ \t].*)?$')
COMMIT_HASH_COMMENT_RE = re.compile(r'^#(?!#)(?:[ \t].*)?$')
COMMIT_SCISSOR_RE = re.compile(r'^#[ \t]*-+[ \t]*>8[ \t]*-+[ \t]*$')

HEADING_NUM_PREFIX_RE = re.compile(r'^\d+(?:\.\d+)*\.?\s+')
APPENDIX_TITLE_RE = re.compile(r'^(?:appendix\b|implementation\s+reference\b)')
FOR_AGENTS_TITLE_RE = re.compile(r'^for\s+agents\b')

FENCE_OPEN_RE = re.compile(r'^[ \t]*(`{3,}|~{3,})(.*)$')
_DIRECTIVE_LINT_RE = re.compile(
    r'^lint-prose:\s*(disable-next-line|disable|enable)'
    r'(?:\s+\[?([A-Za-z0-9_.,\s-]+)\]?)?$',
    re.IGNORECASE,
)
_RULE_SPLIT_RE = re.compile(r'[,\s]+')
_FOOTNOTE_STOP_ZONES = (
    models.LineZone.HORIZONTAL_RULE
    | models.LineZone.SETEXT_UNDERLINE
    | models.LineZone.TABLE
)


def compute_line_starts(lines: Sequence[str]) -> tuple[int, ...]:
  r"""Returns 0-based character start offsets for `'\n'.join(lines)`."""
  starts: list[int] = []
  offset = 0
  for line in lines:
    starts.append(offset)
    offset += len(line) + 1
  return tuple(starts)


def next_nonblank_index(lines: Sequence[str], start: int) -> int:
  """Returns the first index >= `start` with non-whitespace text, or `len`."""
  line_index = start
  line_count = len(lines)
  while line_index < line_count and not lines[line_index].strip():
    line_index += 1
  return line_index


def is_escaped(text: Sequence[str], index: int) -> bool:
  r"""Returns True when `text[index]` is preceded by an odd number of `\`."""
  pos = index - 1
  while pos >= 0 and text[pos] == '\\':
    pos -= 1
  return ((index - 1 - pos) % 2) == 1


def scan_backtick_span(line: str, start: int) -> tuple[int, int | None, int]:
  """Scans a CommonMark backtick run starting at `start`.

  Args:
    line: Source line text.
    start: 0-based index of the opening backtick run.

  Returns:
    Tuple `(in_start, in_end, next_pos)`. When no matching closing backtick run
    is found on `line`, `in_end` is None and `next_pos` equals `in_start`.
  """
  line_len = len(line)
  tick_end = start
  while tick_end < line_len and line[tick_end] == '`':
    tick_end += 1
  tick_len = tick_end - start
  search = tick_end
  while search < line_len:
    if line[search] != '`':
      search += 1
      continue
    close_end = search
    while close_end < line_len and line[close_end] == '`':
      close_end += 1
    if close_end - search == tick_len:
      return (tick_end, search, close_end)
    search = close_end
  return (tick_end, None, tick_end)


def iter_backtick_spans(line: str) -> Iterator[tuple[int, int, int, int]]:
  """Yields `(start, inner_start, inner_end, end)` for unescaped backticks.

  Args:
    line: Source line text to scan.

  Yields:
    Sorted non-overlapping `(start, inner_start, inner_end, end)` tuples for
    each valid unescaped inline backtick span on `line`.
  """
  if '`' not in line:
    return
  pos = 0
  line_len = len(line)
  while pos < line_len:
    if line[pos] != '`' or is_escaped(line, pos):
      pos += 1
      continue
    inner_start, inner_end, next_pos = scan_backtick_span(line, pos)
    if inner_end is not None:
      yield (pos, inner_start, inner_end, next_pos)
    pos = next_pos


def match_fence_open(line: str) -> tuple[str, int] | None:
  """Returns `(fence_char, fence_len)` if `line` opens a fence, or None."""
  fence_match = FENCE_OPEN_RE.match(line)
  if not fence_match:
    return None
  marker, info_string = fence_match.group(1), fence_match.group(2)
  if marker[0] == '`' and '`' in info_string:
    return None
  return (marker[0], len(marker))


def is_fence_close(line: str, fence_char: str, fence_len: int) -> bool:
  """Returns True when `line` closes a fenced block of `fence_char`."""
  stripped = line.strip()
  return len(stripped) >= fence_len and stripped == fence_char * len(stripped)


def commit_comment_indices(source_lines: Sequence[str]) -> frozenset[int]:
  """Returns 0-based indices of fence-aware commit comments and diff blocks."""
  line_count = len(source_lines)
  ignored: set[int] = set()
  fence_char = ''
  fence_len = 0
  for line_index, line in enumerate(source_lines):
    if fence_char:
      if is_fence_close(line, fence_char, fence_len):
        fence_char, fence_len = '', 0
      continue
    if COMMIT_SCISSOR_RE.match(line):
      ignored.update(range(line_index, line_count))
      break
    if COMMIT_JJ_COMMENT_RE.match(line) or COMMIT_HASH_COMMENT_RE.match(line):
      ignored.add(line_index)
      continue
    if opened := match_fence_open(line):
      fence_char, fence_len = opened
  return frozenset(ignored)


def starts_block(line: str) -> bool:
  """Returns True when `line` starts a Markdown heading, list, or quote."""
  return bool(
      ATX_HEADING_RE.match(line)
      or LIST_ANY_ITEM_RE.match(line)
      or line.lstrip().startswith('>')
  )


def starts_org_block(line: str) -> bool:
  """Returns True when `line` starts an Org-mode heading or list item."""
  return bool(ORG_HEADING_RE.match(line) or ORG_LIST_ANY_ITEM_RE.match(line))


def build_source_document(
    source_text: str, filename: str = '<stdin>'
) -> models.SourceDocument:
  """Builds Stage 1 `SourceDocument` from raw text."""
  source_lines = tuple(source_text.splitlines())
  return models.SourceDocument(
      filename=filename,
      source_text=source_text,
      source_lines=source_lines,
      line_starts=compute_line_starts(source_lines),
  )


def apply_directive(
    comment_body: str,
    lint_disabled: frozenset[str],
    next_disabled: frozenset[str],
    vale_off: bool,
    keep_active: bool,
) -> tuple[frozenset[str], frozenset[str], bool, bool]:
  """Updates inline directive suppression state from one comment body."""
  body = comment_body.strip()
  if not body:
    return (lint_disabled, next_disabled, vale_off, keep_active)

  if directive_match := _DIRECTIVE_LINT_RE.match(body):
    action = directive_match.group(1).lower()
    raw_rules = (directive_match.group(2) or '').strip()
    if raw_rules:
      rules = frozenset(
          token.lower() for token in _RULE_SPLIT_RE.split(raw_rules) if token
      )
    else:
      rules = frozenset({'*'})
    if action == 'disable-next-line':
      return (lint_disabled, next_disabled | rules, vale_off, keep_active)
    if action == 'disable':
      return (lint_disabled | rules, next_disabled, vale_off, keep_active)
    updated = lint_disabled - rules if raw_rules else frozenset()
    return (updated, next_disabled, vale_off, keep_active)

  normalized = ' '.join(body.lower().split())
  if normalized in ('vale off', 'vale on'):
    return (lint_disabled, next_disabled, normalized == 'vale off', keep_active)
  if normalized in ('keep', '/keep'):
    return (lint_disabled, next_disabled, vale_off, normalized == 'keep')
  return (lint_disabled, next_disabled, vale_off, keep_active)


def _mask_frontmatter_and_fences(
    source_lines: Sequence[str],
    initial_zones: Sequence[models.LineZone] | None = None,
) -> tuple[list[str], list[models.LineZone]]:
  """Masks YAML/TOML frontmatter and fenced code blocks, keeping lengths."""
  line_count = len(source_lines)
  zones = (
      list(initial_zones)
      if initial_zones is not None
      else [models.LineZone.NONE] * line_count
  )
  uncommented = [
      ' ' * len(line) if (zone & models.CODE_OR_FRONTMATTER) else line
      for line, zone in zip(source_lines, zones, strict=True)
  ]
  premasked = models.CODE_OR_FRONTMATTER | models.LineZone.QUOTE

  if line_count and not (zones[0] & premasked):
    first_line = source_lines[0].lstrip('\ufeff').strip()
    close_delims: tuple[str, ...] = ()
    if first_line == '---':
      close_delims = ('---', '...')
    elif first_line == '+++':
      close_delims = ('+++',)
    if close_delims:
      for end_index in range(1, line_count):
        if zones[end_index] & premasked:
          break
        if source_lines[end_index].strip() in close_delims:
          for line_index in range(end_index + 1):
            zones[line_index] |= models.LineZone.FRONTMATTER
            uncommented[line_index] = ' ' * len(source_lines[line_index])
          break

  fence_char = ''
  fence_len = 0
  for line_index, line in enumerate(source_lines):
    if zones[line_index] & premasked:
      continue
    if fence_char:
      zones[line_index] |= models.LineZone.FENCE
      uncommented[line_index] = ' ' * len(line)
      if is_fence_close(line, fence_char, fence_len):
        fence_char, fence_len = '', 0
      continue
    if opened := match_fence_open(line):
      fence_char, fence_len = opened
      zones[line_index] |= models.LineZone.FENCE
      uncommented[line_index] = ' ' * len(line)

  return (uncommented, zones)


def mask_block_structures(
    source: models.SourceDocument,
    initial_zones: Sequence[models.LineZone] | None = None,
) -> models.BlockMaskedDocument:
  """Masks frontmatter, fences, and HTML comments while preserving lengths.

  Args:
    source: Stage 1 source document.
    initial_zones: Optional per-line `LineZone` bitmasks aligned with
      `source.source_lines`, or None to start every line at `LineZone.NONE`.
      Lines pre-marked with `CODE_OR_FRONTMATTER` are pre-blanked in
      `uncommented_lines`; lines pre-marked with `CODE_OR_FRONTMATTER` or
      `LineZone.QUOTE` skip YAML/TOML frontmatter, fence, and HTML comment
      scanning.

  Returns:
    Stage 2 `BlockMaskedDocument` with length-preserving `uncommented_lines`,
    merged zone flags, and per-line directive suppressions.
  """
  uncommented, zones = _mask_frontmatter_and_fences(
      source.source_lines, initial_zones=initial_zones
  )
  suppressions: list[models.LineSuppression] = []
  lint_disabled: frozenset[str] = frozenset()
  next_disabled: frozenset[str] = frozenset()
  vale_off = False
  keep_active = False
  in_comment = False
  comment_parts: list[str] = []
  skip_comment_zones = models.CODE_OR_FRONTMATTER | models.LineZone.QUOTE

  for line_index, line in enumerate(source.source_lines):
    per_line_disabled = next_disabled
    next_disabled = frozenset()
    if not (zones[line_index] & skip_comment_zones) and (
        in_comment or '<!--' in line
    ):
      chars = list(uncommented[line_index])
      pos = 0
      line_len = len(line)
      while pos < line_len:
        if not in_comment:
          if line[pos] == '`' and not is_escaped(line, pos):
            _, _, pos = scan_backtick_span(line, pos)
            continue
          if not line.startswith('<!--', pos):
            pos += 1
            continue
          blank_from = pos
          pos += 4
          in_comment = True
          comment_parts = []
        else:
          blank_from = pos
        end_index = line.find('-->', pos)
        if end_index == -1:
          comment_parts.append(line[pos:])
          chars[blank_from:line_len] = [' '] * (line_len - blank_from)
          break
        comment_parts.append(line[pos:end_index])
        chars[blank_from : end_index + 3] = [' '] * (end_index + 3 - blank_from)
        lint_disabled, next_disabled, vale_off, keep_active = apply_directive(
            ''.join(comment_parts),
            lint_disabled,
            next_disabled,
            vale_off,
            keep_active,
        )
        in_comment = False
        pos = end_index + 3
      uncommented[line_index] = ''.join(chars)

    effective_disabled = lint_disabled | per_line_disabled
    if keep_active:
      effective_disabled |= frozenset({'*'})
    suppressions.append(models.LineSuppression(effective_disabled, vale_off))

  return models.BlockMaskedDocument(
      source=source,
      uncommented_lines=tuple(uncommented),
      zones=tuple(zones),
      suppressions=tuple(suppressions),
  )


def mark_footnotes(
    source_lines: Sequence[str],
    uncommented_lines: Sequence[str],
    base_zones: Sequence[models.LineZone],
) -> tuple[models.LineZone, ...]:
  """Returns updated zones with multi-line Markdown footnote blocks marked."""
  line_count = len(source_lines)
  zones = list(base_zones)
  line_index = 0
  while line_index < line_count:
    if zones[line_index] & (
        models.CODE_OR_FRONTMATTER
        | models.LineZone.TABLE
        | models.LineZone.QUOTE
    ) or not FOOTNOTE_DEF_RE.match(uncommented_lines[line_index]):
      line_index += 1
      continue
    zones[line_index] |= models.LineZone.FOOTNOTE
    cursor = line_index + 1
    while cursor < line_count:
      if zones[cursor] & (models.CODE_OR_FRONTMATTER | models.LineZone.QUOTE):
        if (zones[cursor] & models.LineZone.FENCE) and source_lines[
            cursor
        ].startswith(('    ', '\t')):
          zones[cursor] |= models.LineZone.FOOTNOTE
          cursor += 1
          continue
        break
      candidate = uncommented_lines[cursor]
      if not candidate.strip():
        lookahead = next_nonblank_index(uncommented_lines, cursor + 1)
        if lookahead < line_count and source_lines[lookahead].startswith(
            ('    ', '\t')
        ):
          for blank_index in range(cursor, lookahead):
            zones[blank_index] |= models.LineZone.FOOTNOTE
          cursor = lookahead
          continue
        break
      if not candidate.startswith(('    ', '\t')) and (
          (zones[cursor] & _FOOTNOTE_STOP_ZONES)
          or FOOTNOTE_DEF_RE.match(candidate)
          or HTML_BLOCK_TAG_RE.match(candidate)
          or starts_block(candidate)
          or not uncommented_lines[cursor - 1].strip()
      ):
        break
      zones[cursor] |= models.LineZone.FOOTNOTE
      cursor += 1
    line_index = cursor
  return tuple(zones)


def _extract_heading(
    uncommented_lines: Sequence[str],
    zones: Sequence[models.LineZone],
    line_index: int,
) -> tuple[int, str]:
  """Returns `(heading_level, title)` for an ATX or Setext heading line."""
  line = uncommented_lines[line_index]
  if atx_match := ATX_HEADING_RE.match(line):
    return (len(atx_match.group(1)), atx_match.group(2).strip())
  if line_index + 1 < len(uncommented_lines) and (
      zones[line_index + 1] & models.LineZone.SETEXT_UNDERLINE
  ):
    level = (
        1 if uncommented_lines[line_index + 1].strip().startswith('=') else 2
    )
    return (level, line.strip())
  return (0, '')


def advance_top_metadata_state(
    uncommented_lines: Sequence[str],
    line_index: int,
    top_state: TopMetadataState,
    *,
    item_re: re.Pattern[str] = UNORDERED_ITEM_RE,
) -> tuple[TopMetadataState, bool]:
  """Advances top-metadata unordered list tracking for one non-heading line.

  Args:
    uncommented_lines: Stage 2 uncommented lines.
    line_index: 0-based index of the current non-heading line.
    top_state: Current top-metadata state machine value.
    item_re: Regex matching an unordered list item line in the active syntax.

  Returns:
    Tuple `(next_state, is_top_metadata)` where `next_state` is the updated
    `TopMetadataState` and `is_top_metadata` is True when `line_index` belongs
    to the top-of-document metadata list.
  """
  line = uncommented_lines[line_index]
  if top_state == 'after_title':
    if not line.strip():
      return ('after_title', False)
    if item_re.match(line):
      return ('in_list', True)
    return ('done', False)
  if top_state != 'in_list':
    return (top_state, False)
  if item_re.match(line) or (line.strip() and line.startswith((' ', '\t'))):
    return ('in_list', True)
  if not line.strip():
    lookahead = next_nonblank_index(uncommented_lines, line_index + 1)
    if lookahead < len(uncommented_lines) and item_re.match(
        uncommented_lines[lookahead]
    ):
      return ('in_list', True)
  return ('done', False)


def mark_list_items(
    source_lines: Sequence[str],
    uncommented_lines: Sequence[str],
    zones: MutableSequence[models.LineZone],
    *,
    item_re: re.Pattern[str],
    extra_boundary_res: Sequence[re.Pattern[str]] = (),
    stop_on_blockquote: bool = False,
) -> None:
  """Marks `LineZone.LIST_ITEM` on list items and their continuation lines.

  A loose list continues across blank lines only through lines whose raw
  source is indented, so `<!-- note --> Prose` (indented only after comment
  masking) ends the list. Fences, tables, and quotes stay inside the list when
  their opening line is indented, while a column-0 one ends it.

  Args:
    source_lines: Raw source lines aligned with `uncommented_lines`.
    uncommented_lines: Stage 2 uncommented lines.
    zones: Mutable per-line `LineZone` sequence updated in place.
    item_re: Regex matching a list item start line in the active syntax.
    extra_boundary_res: Regexes for non-list block boundaries (for example, HTML
      block tags, footnote definitions, link definitions, or Org keywords).
    stop_on_blockquote: When True, treats lines starting with `>` as list
      boundaries (Markdown blockquotes).
  """
  skip_mask = models.NON_PROSE | models.LineZone.TABLE | models.LineZone.HEADING
  hard_reset_mask = (
      models.LineZone.HEADING
      | models.LineZone.HORIZONTAL_RULE
      | models.LineZone.SETEXT_UNDERLINE
      | models.LineZone.FRONTMATTER
      | models.LineZone.NOEXPORT
  )
  embedded_mask = (
      models.LineZone.FENCE | models.LineZone.TABLE | models.LineZone.QUOTE
  )
  in_list_item = False
  in_loose_list = False
  active_embedded = models.LineZone.NONE
  for line_index, line in enumerate(uncommented_lines):
    zone = zones[line_index]
    is_indented = source_lines[line_index].startswith((' ', '\t'))
    if zone & skip_mask:
      in_list_item = False
      embedded = zone & embedded_mask
      if zone & hard_reset_mask:
        in_loose_list = False
      elif embedded and not (embedded & active_embedded) and not is_indented:
        in_loose_list = False
      active_embedded = embedded
      continue
    active_embedded = models.LineZone.NONE
    if not line.strip():
      in_list_item = False
      continue
    if (stop_on_blockquote and line.lstrip().startswith('>')) or any(
        pattern.match(line) for pattern in extra_boundary_res
    ):
      in_list_item = False
      in_loose_list = False
      continue
    if item_re.match(line):
      zones[line_index] |= models.LineZone.LIST_ITEM
      in_list_item = True
      in_loose_list = True
      continue
    if in_list_item or (in_loose_list and is_indented):
      zones[line_index] |= models.LineZone.LIST_ITEM
      in_list_item = True
      continue
    in_list_item = False
    in_loose_list = False


def mark_section_and_details_zones(
    source_lines: Sequence[str],
    uncommented_lines: Sequence[str],
    prose_lines: Sequence[str],
    base_zones: Sequence[models.LineZone],
) -> tuple[tuple[models.LineZone, ...], tuple[models.Heading, ...]]:
  """Marks section, `DETAILS`, `HEADING`, and `LIST_ITEM` zones and headings.

  Args:
    source_lines: Raw source lines, used to judge list continuation indent.
    uncommented_lines: Stage 2 uncommented lines.
    prose_lines: Stage 3 prose lines with inline code masked.
    base_zones: Per-line `LineZone` flags from earlier masking stages.

  Returns:
    `(zones, headings)`: the updated per-line zones and parsed Markdown
    headings in document order.
  """
  # Scan `<details>` tags strictly against code-masked `prose_lines` so literal
  # inline mentions like `` `<details>` `` never open a `DETAILS` zone.
  zones = list(base_zones)
  headings: list[models.Heading] = []
  in_appendix = False
  in_for_agents = False
  seen_h1 = False
  seen_h2 = False
  appendix_level = 0
  agents_level = 0
  details_depth = 0
  top_state: TopMetadataState = 'before_title'

  for line_index, prose_line in enumerate(prose_lines):
    if zones[line_index] & (models.CODE_OR_FRONTMATTER | models.LineZone.QUOTE):
      if in_appendix:
        zones[line_index] |= models.LineZone.APPENDIX
      if in_for_agents:
        zones[line_index] |= models.LineZone.FOR_AGENTS
      if details_depth > 0:
        zones[line_index] |= models.LineZone.DETAILS
      continue

    opens = len(DETAILS_OPEN_RE.findall(prose_line))
    closes = len(DETAILS_CLOSE_RE.findall(prose_line))
    if details_depth > 0 or opens > 0:
      zones[line_index] |= models.LineZone.DETAILS
    details_depth = max(0, details_depth + opens - closes)

    if zones[line_index] & (models.NON_PROSE | models.LineZone.TABLE):
      heading_level, title = (0, '')
    else:
      heading_level, title = _extract_heading(
          uncommented_lines, zones, line_index
      )
    if heading_level > 0:
      zones[line_index] |= models.LineZone.HEADING
      headings.append(
          models.Heading(
              line=line_index + 1,
              level=heading_level,
              text=title,
              raw=uncommented_lines[line_index],
          )
      )
      normalized = HEADING_NUM_PREFIX_RE.sub('', title).lower()
      if heading_level == 1:
        in_appendix = False
        in_for_agents = False
        top_state = 'done' if seen_h1 else 'after_title'
        seen_h1 = True
      else:
        seen_h2 = True
        top_state = 'done'
        if in_appendix and heading_level <= appendix_level:
          in_appendix = False
        if in_for_agents and heading_level <= agents_level:
          in_for_agents = False
        if APPENDIX_TITLE_RE.match(normalized):
          in_appendix = True
          appendix_level = heading_level
        if FOR_AGENTS_TITLE_RE.match(normalized):
          in_for_agents = True
          agents_level = heading_level
    elif seen_h1 and not seen_h2:
      top_state, is_top_meta = advance_top_metadata_state(
          uncommented_lines, line_index, top_state
      )
      if is_top_meta:
        zones[line_index] |= models.LineZone.TOP_METADATA

    if in_appendix:
      zones[line_index] |= models.LineZone.APPENDIX
    if in_for_agents:
      zones[line_index] |= models.LineZone.FOR_AGENTS

  mark_list_items(
      source_lines,
      uncommented_lines,
      zones,
      item_re=LIST_ANY_ITEM_RE,
      extra_boundary_res=(HTML_BLOCK_TAG_RE, FOOTNOTE_DEF_RE, LINK_DEF_RE),
      stop_on_blockquote=True,
  )
  return (tuple(zones), tuple(headings))


def is_cl_blank_line(
    cl_footer_spans: models.ClFooterSpans,
    line_index: int,
    line: str,
    zone: models.LineZone,
) -> bool:
  """Returns whether a CL line should be blanked for prose backends.

  Args:
    cl_footer_spans: Trailer and footer spans from
      `rules_cl.locate_cl_trailers_and_footers`.
    line_index: 0-based index of `line` in the source document.
    line: Raw source line.
    zone: `LineZone` flags for `line`.

  Returns:
    True for ignored trailer lines, trailing footers, `<details>` lines, and
    any other `KEY=value` footer-tag line.
  """
  return (
      line_index in cl_footer_spans.ignored_indices
      or line_index in cl_footer_spans.footer_indices
      or bool(zone & models.LineZone.DETAILS)
      or bool(FOOTER_TAG_RE.match(line.strip()))
  )
