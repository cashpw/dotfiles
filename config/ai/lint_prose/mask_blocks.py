"""Pure block-level Markdown parsers, zone scanners, and shared structure."""

from collections.abc import Iterator, Sequence, Set
import re

from . import models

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

_FENCE_OPEN_RE = re.compile(r'^[ \t]*(`{3,}|~{3,})(.*)$')
_DIRECTIVE_LINT_RE = re.compile(
    r'^lint-prose:\s*(disable-next-line|disable|enable)'
    r'(?:\s+\[?([A-Za-z0-9_.,\s-]+)\]?)?$',
    re.IGNORECASE,
)
_RULE_SPLIT_RE = re.compile(r'[,\s]+')
_HEADING_NUM_PREFIX_RE = re.compile(r'^\d+(?:\.\d+)*\.?\s+')
_APPENDIX_TITLE_RE = re.compile(r'^(?:appendix\b|implementation\s+reference\b)')
_FOR_AGENTS_TITLE_RE = re.compile(r'^for\s+agents\b')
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


def starts_block(line: str) -> bool:
  """Returns True when `line` starts a heading, list item, or blockquote."""
  return bool(
      ATX_HEADING_RE.match(line)
      or LIST_ANY_ITEM_RE.match(line)
      or line.lstrip().startswith('>')
  )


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


def _apply_directive(
    comment_body: str,
    lint_disabled: frozenset[str],
    next_disabled: frozenset[str],
    vale_off: bool,
    keep_active: bool,
) -> tuple[frozenset[str], frozenset[str], bool, bool]:
  """Updates inline directive suppression state from one HTML comment body."""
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
) -> tuple[list[str], list[models.LineZone]]:
  """Masks YAML frontmatter and fenced code blocks while preserving lengths."""
  line_count = len(source_lines)
  zones = [models.LineZone.NONE] * line_count
  uncommented = list(source_lines)

  if line_count and source_lines[0].lstrip('\ufeff').strip() == '---':
    for end_index in range(1, line_count):
      if source_lines[end_index].strip() in ('---', '...'):
        for line_index in range(end_index + 1):
          zones[line_index] |= models.LineZone.FRONTMATTER
          uncommented[line_index] = ' ' * len(source_lines[line_index])
        break

  fence_char = ''
  fence_len = 0
  for line_index, line in enumerate(source_lines):
    if zones[line_index] & models.LineZone.FRONTMATTER:
      continue
    if fence_char:
      zones[line_index] |= models.LineZone.FENCE
      uncommented[line_index] = ' ' * len(line)
      stripped = line.strip()
      if len(stripped) >= fence_len and stripped == fence_char * len(stripped):
        fence_char = ''
        fence_len = 0
      continue
    fence_match = _FENCE_OPEN_RE.match(line)
    if not fence_match:
      continue
    marker, info_string = fence_match.group(1), fence_match.group(2)
    if marker[0] == '`' and '`' in info_string:
      continue
    fence_char, fence_len = marker[0], len(marker)
    zones[line_index] |= models.LineZone.FENCE
    uncommented[line_index] = ' ' * len(line)

  return (uncommented, zones)


def mask_block_structures(
    source: models.SourceDocument,
) -> models.BlockMaskedDocument:
  """Masks frontmatter, fences, and HTML comments while preserving lengths."""
  uncommented, zones = _mask_frontmatter_and_fences(source.source_lines)
  suppressions: list[models.LineSuppression] = []
  lint_disabled: frozenset[str] = frozenset()
  next_disabled: frozenset[str] = frozenset()
  vale_off = False
  keep_active = False
  in_comment = False
  comment_parts: list[str] = []

  for line_index, line in enumerate(source.source_lines):
    per_line_disabled = next_disabled
    next_disabled = frozenset()
    if not (zones[line_index] & models.CODE_OR_FRONTMATTER) and (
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
        lint_disabled, next_disabled, vale_off, keep_active = _apply_directive(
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
        models.CODE_OR_FRONTMATTER | models.LineZone.TABLE
    ) or not FOOTNOTE_DEF_RE.match(uncommented_lines[line_index]):
      line_index += 1
      continue
    zones[line_index] |= models.LineZone.FOOTNOTE
    cursor = line_index + 1
    while cursor < line_count:
      if zones[cursor] & models.CODE_OR_FRONTMATTER:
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


def _advance_top_metadata_state(
    uncommented_lines: Sequence[str], line_index: int, top_state: str
) -> tuple[str, bool]:
  """Advances H1 top-metadata list tracking for one non-heading line."""
  line = uncommented_lines[line_index]
  if top_state == 'after_h1':
    if not line.strip():
      return ('after_h1', False)
    if UNORDERED_ITEM_RE.match(line):
      return ('in_list', True)
    return ('done', False)
  if top_state != 'in_list':
    return (top_state, False)
  if UNORDERED_ITEM_RE.match(line) or (
      line.strip() and line.startswith((' ', '\t'))
  ):
    return ('in_list', True)
  if not line.strip():
    lookahead = next_nonblank_index(uncommented_lines, line_index + 1)
    if lookahead < len(uncommented_lines) and UNORDERED_ITEM_RE.match(
        uncommented_lines[lookahead]
    ):
      return ('in_list', True)
  return ('done', False)


def mark_section_and_details_zones(
    uncommented_lines: Sequence[str],
    prose_lines: Sequence[str],
    base_zones: Sequence[models.LineZone],
) -> tuple[models.LineZone, ...]:
  """Marks `APPENDIX`, `FOR_AGENTS`, `TOP_METADATA`, and `DETAILS` zones."""
  # Scan `<details>` tags strictly against code-masked `prose_lines` so literal
  # inline mentions like `` `<details>` `` never open a `DETAILS` zone.
  zones = list(base_zones)
  in_appendix = False
  in_for_agents = False
  seen_h1 = False
  seen_h2 = False
  appendix_level = 0
  agents_level = 0
  details_depth = 0
  top_state = 'before_h1'

  for line_index, prose_line in enumerate(prose_lines):
    if zones[line_index] & models.CODE_OR_FRONTMATTER:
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

    heading_level, title = _extract_heading(
        uncommented_lines, zones, line_index
    )
    if heading_level > 0:
      normalized = _HEADING_NUM_PREFIX_RE.sub('', title).lower()
      if heading_level == 1:
        in_appendix = False
        in_for_agents = False
        top_state = 'done' if seen_h1 else 'after_h1'
        seen_h1 = True
      else:
        seen_h2 = True
        top_state = 'done'
        if in_appendix and heading_level <= appendix_level:
          in_appendix = False
        if in_for_agents and heading_level <= agents_level:
          in_for_agents = False
        if _APPENDIX_TITLE_RE.match(normalized):
          in_appendix = True
          appendix_level = heading_level
        if _FOR_AGENTS_TITLE_RE.match(normalized):
          in_for_agents = True
          agents_level = heading_level
    elif seen_h1 and not seen_h2:
      top_state, is_top_meta = _advance_top_metadata_state(
          uncommented_lines, line_index, top_state
      )
      if is_top_meta:
        zones[line_index] |= models.LineZone.TOP_METADATA

    if in_appendix:
      zones[line_index] |= models.LineZone.APPENDIX
    if in_for_agents:
      zones[line_index] |= models.LineZone.FOR_AGENTS

  return tuple(zones)


def iter_prose_paragraphs(
    doc: models.MaskedDocument,
    *,
    skip_zones: models.LineZone,
    eligible_lines: Set[int] | None = None,
) -> Iterator[tuple[int, ...]]:
  """Yields contiguous eligible prose line-index tuples for each paragraph.

  Args:
    doc: Masked document to segment into paragraphs.
    skip_zones: Bitmask of `LineZone` flags that break or exclude lines.
    eligible_lines: Optional set of allowed 0-based line indices, or None to
      treat all non-skipped, non-boundary lines as eligible.

  Yields:
    Tuples of 0-based line indices forming each prose paragraph.
  """
  current: list[int] = []
  for line_index, line in enumerate(doc.uncommented_lines):
    is_boundary = (
        not line.strip()
        or bool(doc.zones[line_index] & skip_zones)
        or (eligible_lines is not None and line_index not in eligible_lines)
        or bool(HTML_BLOCK_TAG_RE.match(line))
        or bool(LINK_DEF_RE.match(line))
    )
    if is_boundary:
      if current:
        yield tuple(current)
        current = []
      continue
    if current and starts_block(line):
      yield tuple(current)
      current = []
    current.append(line_index)
  if current:
    yield tuple(current)


def locate_cl_trailers_and_footers(
    source_lines: Sequence[str], ignore_prefixes: Sequence[str]
) -> models.ClFooterSpans:
  """Locates ignored trailer blocks and trailing `KEY=value` footer tags."""
  line_count = len(source_lines)
  ignored: set[int] = set()
  if ignore_prefixes:
    prefixes = tuple(ignore_prefixes)
    line_index = 0
    while line_index < line_count:
      if not source_lines[line_index].lstrip().startswith(prefixes):
        line_index += 1
        continue
      ignored.add(line_index)
      line_index += 1
      while line_index < line_count:
        next_line = source_lines[line_index]
        is_cont = next_line.startswith(
            (' ', '\t')
        ) or next_line.lstrip().startswith(prefixes)
        if (
            not next_line.strip()
            or FOOTER_TAG_RE.match(next_line.strip())
            or not is_cont
        ):
          break
        ignored.add(line_index)
        line_index += 1

  line_index = line_count - 1
  while line_index >= 0 and (
      not source_lines[line_index].strip() or line_index in ignored
  ):
    line_index -= 1

  footers: set[int] = set()
  while line_index >= 0:
    if line_index in ignored:
      line_index -= 1
      continue
    stripped = source_lines[line_index].strip()
    if not stripped or not FOOTER_TAG_RE.match(stripped):
      break
    footers.add(line_index)
    line_index -= 1

  return models.ClFooterSpans(
      ignored_indices=frozenset(ignored),
      footer_indices=frozenset(footers),
      footer_values=frozenset(source_lines[idx].strip() for idx in footers),
  )
