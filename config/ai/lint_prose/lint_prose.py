#!/usr/bin/env python3
"""Composable personal prose linter with structural, safety, and Vale checks.

Pure Python standard library module that runs directly as a CLI, imports
in-process from hooks and tests, and supports data-driven local overlays
without coupling to any specific repository layout.
"""

import bisect
from collections.abc import Mapping, Sequence
import dataclasses
import json
import os
import re
import sys
import types
from typing import Any, Literal, NamedTuple

SCHEMA_VERSION = '1'
SUPPORTED_PROFILES: frozenset[str] = frozenset({'human-doc', 'cl-desc', 'bug'})
DEFAULT_VALE_TIMEOUT_S = 5.0


def _resolve_base_dir() -> str:
  """Returns the directory containing `profiles.json`, supporting symlinks."""
  local_dir = os.path.dirname(os.path.abspath(__file__))
  if os.path.isfile(os.path.join(local_dir, 'profiles.json')):
    return local_dir
  return os.path.dirname(os.path.realpath(__file__))


_BASE_DIR = _resolve_base_dir()
_OVERLAY_ENV_VAR = 'LINT_PROSE_OVERLAY_DIR'
_VALE_ENV_STRIP: frozenset[str] = frozenset(
    {'VALE_CONFIG_PATH', 'VALE_STYLES_PATH'}
)

Severity = Literal['error', 'warning', 'info']
Backend = Literal['structural', 'vale']

# Per-line zone and suppression bit flags stored in `_MaskedDoc.flags`.
_FM, _FENCE, _HR, _SETEXT, _TABLE, _FOOTNOTE = (1, 2, 4, 8, 16, 32)
_APPENDIX, _FOR_AGENTS, _TOP_META, _DETAILS, _VALE_OFF = (
    64, 128, 256, 512, 1024
)
_CODE_OR_FM = _FM | _FENCE
_NON_PROSE = _CODE_OR_FM | _HR | _SETEXT
_DENSITY_SKIP = (
    _NON_PROSE | _TABLE | _FOOTNOTE | _APPENDIX | _FOR_AGENTS | _DETAILS
)
_WALL_SKIP = _NON_PROSE | _TABLE | _FOOTNOTE | _TOP_META
_DETAILS_CAP_SKIP = _NON_PROSE | _TABLE | _DETAILS

_SEVERITY_ORDER: Mapping[str, int] = types.MappingProxyType(
    {'error': 0, 'warning': 1, 'info': 2}
)
_VALE_SEVERITY_MAP: Mapping[str, Severity] = types.MappingProxyType(
    {'error': 'error', 'warning': 'warning', 'suggestion': 'info'}
)

# Shared Markdown structure regexes.
_ATX_HEADING_RE = re.compile(r'^[ \t]*(#{1,6})[ \t]+(.+?)(?:[ \t]+#+[ \t]*)?$')
_FOOTNOTE_DEF_RE = re.compile(r'^[ \t]{0,3}\[\^([A-Za-z0-9_-]+)\]:(.*)$')
_LINK_DEF_RE = re.compile(
    r'^[ \t]{0,3}\[(?!\^)([^\]]+)\]:[ \t]*(<[^>]+>|\S+)(.*)$'
)
_HTML_BLOCK_TAG_RE = re.compile(r'^[ \t]*</?(?:details|summary)\b', re.I)
_UNORDERED_ITEM_RE = re.compile(r'^([ \t]*)([-*+])[ \t]+(.*)$')
_LIST_ANY_ITEM_RE = re.compile(r'^([ \t]*)(?:[-*+]|\d+[.)])[ \t]+(.*)$')
_DETAILS_OPEN_RE = re.compile(r'<details(?:\s+[^>]*)?>', re.I)
_DETAILS_CLOSE_RE = re.compile(r'</details\s*>', re.I)
_WORD_RE = re.compile(r"[A-Za-z0-9]+(?:[-'][A-Za-z0-9]+)*")
_FOOTER_TAG_RE = re.compile(r'^[A-Z][A-Z0-9_]*=.*$')


@dataclasses.dataclass(frozen=True)
class Finding:
  """A single normalized prose lint finding."""

  file: str
  line: int
  col: int
  rule: str
  severity: Severity
  backend: Backend
  match: str
  message: str
  fix: str = ''
  non_overridable: bool = False


@dataclasses.dataclass(frozen=True)
class LintResult:
  """Aggregated lint outcome across one or more inputs."""

  profile: str
  backends: tuple[str, ...]
  skipped_backends: Mapping[str, str]
  findings: tuple[Finding, ...]
  ok: bool


class _Collector:
  """Accumulates structural `Finding` objects for one file."""

  def __init__(self, filename: str) -> None:
    self.filename = filename
    self.findings: list[Finding] = []

  def add(
      self, line: int, col: int, rule: str, match: str, message: str,
      fix: str = '', *, severity: Severity = 'error',
      non_overridable: bool = False,
  ) -> None:
    self.findings.append(
        Finding(
            self.filename, line, col, rule, severity, 'structural',
            match, message, fix, non_overridable,
        )
    )


class _CodeSpan(NamedTuple):
  line: int
  col: int
  content: str


class _LinkDest(NamedTuple):
  url: str
  line: int
  col: int
  is_markdown_link: bool = False


class _MaskedDoc(NamedTuple):
  raw_text: str
  raw_lines: tuple[str, ...]
  prose_lines: tuple[str, ...]
  raw_no_comments_lines: tuple[str, ...]
  flags: tuple[int, ...]
  disabled_rules: tuple[frozenset[str], ...]
  code_spans: tuple[_CodeSpan, ...]
  link_dests: tuple[_LinkDest, ...]
  line_starts: tuple[int, ...]


class _RunConfig(NamedTuple):
  profile: str
  strict: bool
  safety_only: bool
  use_vale: bool
  base_dir: str
  overlay: str | None
  config: Mapping[str, Any]
  vale_bin: str | None
  vale_timeout: float


# --- Configuration loading & overlay resolution ---


def _normalize_severity(raw: str) -> Severity:
  low = raw.lower()
  if low == 'error':
    return 'error'
  return 'info' if low in ('info', 'suggestion') else 'warning'


def _copy_cfg(value: Any) -> Any:
  if isinstance(value, Mapping):
    return {k: _copy_cfg(v) for k, v in value.items()}
  return list(value) if isinstance(value, list) else value


def _deep_merge(
    base: Mapping[str, Any], overlay: Mapping[str, Any]
) -> dict[str, Any]:
  """Merges overlay into base (dicts recursively, lists concatenate)."""
  merged: dict[str, Any] = {k: _copy_cfg(v) for k, v in base.items()}
  for key, value in overlay.items():
    existing = merged.get(key)
    if isinstance(existing, dict) and isinstance(value, Mapping):
      merged[key] = _deep_merge(existing, value)
    elif isinstance(existing, list) and isinstance(value, list):
      merged[key] = existing + list(value)
    else:
      merged[key] = _copy_cfg(value)
  return merged


def _load_json_dict(path: str) -> dict[str, Any]:
  with open(path, encoding='utf-8') as f:
    try:
      data = json.load(f)
    except json.JSONDecodeError as err:
      raise ValueError(f'Invalid JSON in {path}: {err}') from err
  if not isinstance(data, dict):
    raise ValueError(f'Expected JSON object in {path}')
  return data


def _resolve_overlay_dir(
    overlay_dir: str | None = None, base_dir: str | None = None
) -> str | None:
  """Resolves overlay dir: explicit -> env -> sibling -> ~/.config."""
  if overlay_dir:
    expanded = os.path.expanduser(overlay_dir)
    if not os.path.isdir(expanded):
      raise FileNotFoundError(f'Overlay directory not found: {expanded}')
    return os.path.realpath(expanded)
  resolved_base = base_dir if base_dir is not None else _BASE_DIR
  for raw in (
      os.environ.get(_OVERLAY_ENV_VAR, ''),
      os.path.join(resolved_base, 'work_overlay'),
      os.path.join('~', '.config', 'lint_prose', 'overlay'),
  ):
    if raw and os.path.isdir(expanded := os.path.expanduser(raw)):
      return os.path.realpath(expanded)
  return None


def _load_config_resolved(
    base_dir: str, resolved_overlay: str | None
) -> dict[str, Any]:
  base_cfg = _load_json_dict(os.path.join(base_dir, 'profiles.json'))
  if resolved_overlay is None:
    return base_cfg
  overlay_path = os.path.join(resolved_overlay, 'overlay.json')
  if not os.path.isfile(overlay_path):
    return base_cfg
  return _deep_merge(base_cfg, _load_json_dict(overlay_path))


def load_config(
    overlay_dir: str | None = None, base_dir: str | None = None
) -> dict[str, Any]:
  """Loads `profiles.json` and merges optional `<overlay_dir>/overlay.json`."""
  resolved_base = base_dir if base_dir is not None else _BASE_DIR
  return _load_config_resolved(
      resolved_base, _resolve_overlay_dir(overlay_dir, resolved_base)
  )


# --- Zone-aware Markdown & Org-mode maskers ---

_FENCE_OPEN_RE = re.compile(r'^[ \t]*(`{3,}|~{3,})(.*)$')
_HR_RE = re.compile(r'^[ \t]*([-*_])(?:[ \t]*\1){2,}[ \t]*$')
_SETEXT_RE = re.compile(r'^[ \t]*(=+|-+)[ \t]*$')
_ANGLE_AUTOLINK_RE = re.compile(r'<https?://[^>\s]+>')
_BARE_URL_RE = re.compile(r'https?://[^\s<>]+')
_TABLE_SEP_CELL_RE = re.compile(r'^:?-{1,}:?$')
_PIPE_CELL_SPLIT_RE = re.compile(r'(?<!\\)\|')
_COLON_CELL_SPLIT_RE = re.compile(r'(?<!\\):')
_DIRECTIVE_LINT_RE = re.compile(
    r'^lint-prose:\s*(disable-next-line|disable|enable)'
    r'(?:\s+\[?([A-Za-z0-9_.,\s-]+)\]?)?$',
    re.I,
)
_RULE_SPLIT_RE = re.compile(r'[,\s]+')
_HEADING_NUM_PREFIX_RE = re.compile(r'^\d+(?:\.\d+)*\.?\s+')
_APPENDIX_TITLE_RE = re.compile(r'^(?:appendix\b|implementation\s+reference\b)')
_FOR_AGENTS_TITLE_RE = re.compile(r'^for\s+agents\b')
_ORG_BLOCK_RE = re.compile(r'^[ \t]*#\+(BEGIN|END)_(?:SRC|EXAMPLE)\b', re.I)


def _compute_line_starts(lines: Sequence[str]) -> tuple[int, ...]:
  starts: list[int] = []
  offset = 0
  for line in lines:
    starts.append(offset)
    offset += len(line) + 1
  return tuple(starts)


def _offset_to_line_col(
    line_starts: Sequence[int], offset: int
) -> tuple[int, int]:
  if not line_starts:
    return (1, 1)
  idx = max(0, min(bisect.bisect_right(line_starts, offset) - 1,
                   len(line_starts) - 1))
  return (idx + 1, offset - line_starts[idx] + 1)


def _next_nonblank(lines: Sequence[str], start: int) -> int:
  idx = start
  while idx < len(lines) and not lines[idx].strip():
    idx += 1
  return idx


def _is_escaped(text: Sequence[str], idx: int) -> bool:
  pos = idx - 1
  while pos >= 0 and text[pos] == '\\':
    pos -= 1
  return ((idx - 1 - pos) % 2) == 1


def _scan_backtick_span(line: str, pos: int) -> tuple[int, int | None, int]:
  """Scans a CommonMark backtick run at `pos` -> `(inner_start, end, next)`."""
  n = len(line)
  t_end = pos
  while t_end < n and line[t_end] == '`':
    t_end += 1
  t_len = t_end - pos
  search = t_end
  while search < n:
    if line[search] != '`':
      search += 1
      continue
    c_end = search
    while c_end < n and line[c_end] == '`':
      c_end += 1
    if c_end - search == t_len:
      return (t_end, search, c_end)
    search = c_end
  return (t_end, None, t_end)


def _apply_directive(
    comment_body: str, lint_disabled: set[str], next_disabled: set[str],
    vale_off: bool, keep_active: bool,
) -> tuple[bool, bool]:
  """Updates inline directive state from a single HTML comment body."""
  body = comment_body.strip()
  if not body:
    return vale_off, keep_active
  match = _DIRECTIVE_LINT_RE.match(body)
  if match:
    action, raw = match.group(1).lower(), (match.group(2) or '').strip()
    rules = (
        frozenset(t.lower() for t in _RULE_SPLIT_RE.split(raw) if t)
        if raw else frozenset({'*'})
    )
    if action == 'disable-next-line':
      next_disabled.update(rules)
    elif action == 'disable':
      lint_disabled.update(rules)
    elif not raw:
      lint_disabled.clear()
    else:
      lint_disabled.difference_update(rules)
    return vale_off, keep_active

  norm = ' '.join(body.lower().split())
  if norm in ('vale off', 'vale on'):
    vale_off = norm == 'vale off'
  elif norm in ('keep', '/keep'):
    keep_active = norm == 'keep'
  return vale_off, keep_active


def _split_table_row(
    line: str, *, allow_colon: bool = False
) -> list[tuple[str, int, int]] | None:
  """Splits a GFM pipe, pipe-less-edge, or colon-continuation table row."""
  left = len(line) - len(line.lstrip())
  content = line[left : len(line.rstrip())]
  if not content:
    return None
  if allow_colon and content.startswith(':') and content.endswith(':'):
    delim, bounded = ':', True
  elif '|' in content:
    delim, bounded = '|', content.startswith('|') and content.endswith('|')
  else:
    return None

  col_offset = left + (1 if content.startswith(delim) else 0)
  inner = content[1 if content.startswith(delim) else 0 :]
  inner = inner[:-1] if inner.endswith(delim) else inner
  if not inner:
    return None
  raw_cells = (
      _PIPE_CELL_SPLIT_RE if delim == '|' else _COLON_CELL_SPLIT_RE
  ).split(inner)
  if len(raw_cells) < (1 if bounded else 2):
    return None

  cells: list[tuple[str, int, int]] = []
  cursor = col_offset
  for raw in raw_cells:
    lead = len(raw) - len(raw.lstrip())
    trimmed = raw.strip()
    cells.append((trimmed, cursor + lead, cursor + lead + len(trimmed)))
    cursor += len(raw) + 1
  return cells


def _parse_link_dest(line: str, start: int) -> tuple[int, int, int] | None:
  """Parses a Markdown inline link destination starting after `](`."""
  n = len(line)
  j = start
  while j < n and line[j] in (' ', '\t'):
    j += 1
  if j >= n:
    return None

  def scan_to(pos: int, target: str) -> int:
    while pos < n and line[pos] != target:
      pos += 2 if line[pos] == '\\' else 1
    return pos

  if line[j] == '<':
    gt = scan_to(j + 1, '>')
    close = scan_to(gt + 1, ')') if gt < n else n
    return (j + 1, gt, close) if close < n else None

  depth, url_end, k = 0, -1, j
  while k < n:
    ch = line[k]
    if ch == '\\':
      k += 2
      continue
    if ch == '(':
      depth += 1
    elif ch == ')':
      if depth == 0:
        return (j, k if url_end == -1 else url_end, k)
      depth -= 1
    elif ch in (' ', '\t') and depth == 0 and url_end == -1:
      url_end = k
    k += 1
  return None


def _mask_links_and_urls(
    line_text: str, prose_chars: list[str],
    code_ranges: Sequence[tuple[int, int]],
    line_no: int, link_dests: list[_LinkDest],
) -> None:
  """Masks inline Markdown links, reference defs, and bare URLs on one line."""
  if ']:' in line_text and line_text.lstrip().startswith('['):
    ref_m = _LINK_DEF_RE.match(line_text)
    if ref_m:
      raw = ref_m.group(2)
      is_angle = raw.startswith('<')
      link_dests.append(
          _LinkDest(
              raw[1:-1] if is_angle else raw, line_no,
              ref_m.start(2) + (2 if is_angle else 1),
          )
      )
      prose_chars[:] = [' '] * len(prose_chars)
      return

  if '](' in line_text:
    i, n = 0, len(line_text)
    while i < n - 1:
      if (
          line_text[i : i + 2] == ']('
          and not any(a <= i < b for a, b in code_ranges)
          and not _is_escaped(line_text, i)
      ):
        depth, has_open = 0, False
        for pos in range(i - 1, -1, -1):
          if any(a <= pos < b for a, b in code_ranges) or _is_escaped(
              line_text, pos
          ):
            continue
          if line_text[pos] == ']':
            depth += 1
          elif line_text[pos] == '[':
            if depth == 0:
              has_open = True
              break
            depth -= 1
        parsed = _parse_link_dest(line_text, i + 2) if has_open else None
        if parsed is not None:
          u_start, u_end, c_pos = parsed
          if url_text := line_text[u_start:u_end].strip():
            link_dests.append(_LinkDest(url_text, line_no, u_start + 1, True))
          prose_chars[i + 1 : c_pos + 1] = [' '] * (c_pos - i)
          i = c_pos + 1
          continue
      i += 1

  if 'http://' not in line_text and 'https://' not in line_text:
    return
  for regex, is_angle in ((_ANGLE_AUTOLINK_RE, True), (_BARE_URL_RE, False)):
    for m in regex.finditer(''.join(prose_chars)):
      if is_angle:
        url, col, end = m.group(0)[1:-1], m.start() + 2, m.end()
      else:
        url = m.group(0)
        while url and (
            url[-1] in ".,?!:;*_~'\"\u201d\u2019"
            or (url[-1] == ')' and url.count(')') > url.count('('))
        ):
          url = url[:-1]
        if url.lower() in ('http://', 'https://'):
          continue
        col, end = m.start() + 1, m.start() + len(url)
      link_dests.append(_LinkDest(url, line_no, col))
      prose_chars[m.start() : end] = [' '] * (end - m.start())


def _mask_comments(
    raw_lines: Sequence[str], no_comment: list[str], flags: list[int]
) -> tuple[frozenset[str], ...]:
  """Masks HTML comments and records directive suppression state per line."""
  disabled_lines: list[frozenset[str]] = [frozenset()] * len(raw_lines)
  lint_disabled: set[str] = set()
  next_disabled: set[str] = set()
  vale_off = keep_active = in_comment = False
  parts: list[str] = []

  for idx, line in enumerate(raw_lines):
    per_line = set(next_disabled)
    next_disabled.clear()
    if not (flags[idx] & _CODE_OR_FM) and (in_comment or '<!--' in line):
      chars, pos, line_len = list(no_comment[idx]), 0, len(line)
      while pos < line_len:
        if not in_comment:
          if line[pos] == '`':
            _, _, pos = _scan_backtick_span(line, pos)
            continue
          if not line.startswith('<!--', pos):
            pos += 1
            continue
          blank_from, pos, in_comment, parts = pos, pos + 4, True, []
        else:
          blank_from = pos
        end_idx = line.find('-->', pos)
        if end_idx == -1:
          parts.append(line[pos:])
          chars[blank_from:line_len] = [' '] * (line_len - blank_from)
          break
        parts.append(line[pos:end_idx])
        chars[blank_from : end_idx + 3] = [' '] * (end_idx + 3 - blank_from)
        vale_off, keep_active = _apply_directive(
            ''.join(parts), lint_disabled, next_disabled, vale_off, keep_active
        )
        in_comment, pos = False, end_idx + 3
      no_comment[idx] = ''.join(chars)

    if vale_off:
      flags[idx] |= _VALE_OFF
    disabled_lines[idx] = frozenset(
        lint_disabled | per_line | ({'*'} if keep_active else set())
    )
  return tuple(disabled_lines)


def _mark_tables(
    no_comment: Sequence[str], prose: list[str], flags: list[int]
) -> None:
  """Marks GFM pipe, pipe-less-edge, and colon-continuation tables."""
  n = len(no_comment)

  def mask_dashes(idx: int, cells: Sequence[tuple[str, int, int]]) -> None:
    dashes = [(s, e) for text, s, e in cells if text == '---']
    if dashes:
      chars = list(prose[idx])
      for s, e in dashes:
        chars[s:e] = [' '] * (e - s)
      prose[idx] = ''.join(chars)

  idx = 1
  while idx < n:
    if (flags[idx] | flags[idx - 1]) & _NON_PROSE:
      idx += 1
      continue
    sep = _split_table_row(no_comment[idx])
    hdr = (
        _split_table_row(no_comment[idx - 1])
        if sep is not None and all(_TABLE_SEP_CELL_RE.match(c[0]) for c in sep)
        else None
    )
    if hdr is None:
      idx += 1
      continue
    flags[idx - 1] |= _TABLE
    flags[idx] |= _TABLE
    mask_dashes(idx - 1, hdr)
    prose[idx] = ' ' * len(no_comment[idx])
    row = idx + 1
    while row < n:
      cand = no_comment[row]
      if (
          (flags[row] & _NON_PROSE) or not cand.strip()
          or _ATX_HEADING_RE.match(cand) or _HTML_BLOCK_TAG_RE.match(cand)
          or (cells := _split_table_row(cand, allow_colon=True)) is None
      ):
        break
      flags[row] |= _TABLE
      mask_dashes(row, cells)
      row += 1
    idx = row


def _mark_footnotes(
    raw_lines: Sequence[str], no_comment: Sequence[str], flags: list[int]
) -> None:
  """Marks multi-line Markdown footnote definitions and continuations."""
  n, idx = len(raw_lines), 0
  while idx < n:
    if (flags[idx] & (_CODE_OR_FM | _TABLE)) or not _FOOTNOTE_DEF_RE.match(
        no_comment[idx]
    ):
      idx += 1
      continue
    flags[idx] |= _FOOTNOTE
    j = idx + 1
    while j < n:
      if flags[j] & _CODE_OR_FM:
        if (flags[j] & _FENCE) and raw_lines[j].startswith(('    ', '\t')):
          flags[j] |= _FOOTNOTE
          j += 1
          continue
        break
      cand = no_comment[j]
      if not cand.strip():
        look = _next_nonblank(no_comment, j + 1)
        if look < n and raw_lines[look].startswith(('    ', '\t')):
          for k in range(j, look):
            flags[k] |= _FOOTNOTE
          j = look
          continue
        break
      if not cand.startswith(('    ', '\t')) and (
          (flags[j] & (_HR | _SETEXT | _TABLE))
          or _FOOTNOTE_DEF_RE.match(cand) or _ATX_HEADING_RE.match(cand)
          or _HTML_BLOCK_TAG_RE.match(cand) or _LIST_ANY_ITEM_RE.match(cand)
          or cand.lstrip().startswith('>') or not no_comment[j - 1].strip()
      ):
        break
      flags[j] |= _FOOTNOTE
      j += 1
    idx = j


def _mark_zones(no_comment: Sequence[str], flags: list[int]) -> None:
  """Marks `appendix`, `for_agents`, `top_metadata`, and `<details>` zones."""
  n = len(no_comment)
  in_app = in_agents = seen_h1 = seen_h2 = False
  agents_lvl = details_depth = 0
  top_state = 'before_h1'

  for idx, line in enumerate(no_comment):
    if flags[idx] & _CODE_OR_FM:
      flags[idx] |= (
          (_APPENDIX if in_app else 0)
          | (_FOR_AGENTS if in_agents else 0)
          | (_DETAILS if details_depth > 0 else 0)
      )
      continue

    opens = len(_DETAILS_OPEN_RE.findall(line))
    closes = len(_DETAILS_CLOSE_RE.findall(line))
    if details_depth > 0 or opens > 0:
      flags[idx] |= _DETAILS
    details_depth = max(0, details_depth + opens - closes)

    level, title = 0, ''
    if atx := _ATX_HEADING_RE.match(line):
      level, title = len(atx.group(1)), atx.group(2).strip()
    elif idx + 1 < n and (flags[idx + 1] & _SETEXT):
      level = 1 if no_comment[idx + 1].strip()[0] == '=' else 2
      title = line.strip()

    if level > 0:
      norm = _HEADING_NUM_PREFIX_RE.sub('', title).lower()
      if level == 1:
        in_app = in_agents = False
        top_state, seen_h1 = 'done' if seen_h1 else 'after_h1', True
      else:
        seen_h2, top_state = True, 'done'
        if in_agents and level <= agents_lvl:
          in_agents = False
        if _APPENDIX_TITLE_RE.match(norm):
          in_app = True
        if _FOR_AGENTS_TITLE_RE.match(norm):
          in_agents, agents_lvl = True, level
    elif seen_h1 and not seen_h2:
      if top_state == 'after_h1' and line.strip():
        if _UNORDERED_ITEM_RE.match(line):
          top_state = 'in_list'
          flags[idx] |= _TOP_META
        else:
          top_state = 'done'
      elif top_state == 'in_list':
        if _UNORDERED_ITEM_RE.match(line) or (
            line.strip() and line.startswith((' ', '\t'))
        ):
          flags[idx] |= _TOP_META
        elif not line.strip():
          look = _next_nonblank(no_comment, idx + 1)
          if look < n and _UNORDERED_ITEM_RE.match(no_comment[look]):
            flags[idx] |= _TOP_META
          else:
            top_state = 'done'
        else:
          top_state = 'done'

    flags[idx] |= (
        (_APPENDIX if in_app else 0) | (_FOR_AGENTS if in_agents else 0)
    )


def _mask_markdown(text: str) -> _MaskedDoc:
  """Parses and masks a Markdown document while preserving 1-based positions."""
  raw_lines = tuple(text.splitlines())
  n = len(raw_lines)
  flags = [0] * n
  no_comment = list(raw_lines)

  # 1. YAML frontmatter.
  if n and raw_lines[0].lstrip('\ufeff').strip() == '---':
    for end_idx in range(1, n):
      if raw_lines[end_idx].strip() in ('---', '...'):
        for i in range(end_idx + 1):
          flags[i] |= _FM
          no_comment[i] = ' ' * len(raw_lines[i])
        break

  # 2. Fenced code blocks (matching exact char and >= opening length).
  fence_char, fence_len = '', 0
  for idx, line in enumerate(raw_lines):
    if flags[idx] & _FM:
      continue
    if fence_char:
      flags[idx] |= _FENCE
      no_comment[idx] = ' ' * len(line)
      s = line.strip()
      if len(s) >= fence_len and s == fence_char * len(s):
        fence_char, fence_len = '', 0
    elif m := _FENCE_OPEN_RE.match(line):
      marker, info = m.group(1), m.group(2)
      if not (marker[0] == '`' and '`' in info):
        fence_char, fence_len = marker[0], len(marker)
        flags[idx] |= _FENCE
        no_comment[idx] = ' ' * len(line)

  # 3. HTML comments and inline directives.
  disabled_rules = _mask_comments(raw_lines, no_comment, flags)
  no_comment_tuple = tuple(no_comment)
  prose = list(no_comment)

  # 4. Setext underlines, horizontal rules, tables, footnotes, section zones.
  for idx, line in enumerate(no_comment_tuple):
    if flags[idx] & _CODE_OR_FM:
      continue
    if _SETEXT_RE.match(line) and idx > 0:
      prev = no_comment_tuple[idx - 1]
      if (
          prev.strip()
          and not (flags[idx - 1] & _NON_PROSE)
          and not prev.lstrip().startswith('>')
          and '|' not in prev
          and not _ATX_HEADING_RE.match(prev)
          and not _LIST_ANY_ITEM_RE.match(prev)
          and not _HTML_BLOCK_TAG_RE.match(prev)
      ):
        flags[idx] |= _SETEXT
        prose[idx] = ' ' * len(line)
        continue
    if _HR_RE.match(line):
      flags[idx] |= _HR
      prose[idx] = ' ' * len(line)

  _mark_tables(no_comment_tuple, prose, flags)
  _mark_footnotes(raw_lines, no_comment_tuple, flags)
  _mark_zones(no_comment_tuple, flags)

  # 5. Extract and mask inline code spans, Markdown links, and bare URLs.
  code_spans: list[_CodeSpan] = []
  link_dests: list[_LinkDest] = []
  for idx, line_text in enumerate(no_comment_tuple):
    if (flags[idx] & _NON_PROSE) or (
        (flags[idx] & _TABLE) and not prose[idx].strip()
    ):
      continue
    has_bt = '`' in line_text
    has_link = (
        '](' in line_text
        or 'http://' in line_text
        or 'https://' in line_text
        or (']:' in line_text and line_text.lstrip().startswith('['))
    )
    if not (has_bt or has_link):
      continue
    chars = list(prose[idx])
    code_ranges: list[tuple[int, int]] = []
    if has_bt:
      pos, line_len = 0, len(line_text)
      while pos < line_len:
        if line_text[pos] != '`':
          pos += 1
          continue
        t_end, inner_end, nxt = _scan_backtick_span(line_text, pos)
        if inner_end is not None:
          code_ranges.append((pos, nxt))
          code_spans.append(
              _CodeSpan(idx + 1, pos + 1, line_text[t_end:inner_end])
          )
          chars[pos:nxt] = [' '] * (nxt - pos)
        pos = nxt
    if has_link:
      _mask_links_and_urls(line_text, chars, code_ranges, idx + 1, link_dests)
    prose[idx] = ''.join(chars)

  return _MaskedDoc(
      text, raw_lines, tuple(prose), no_comment_tuple, tuple(flags),
      disabled_rules, tuple(code_spans), tuple(link_dests),
      _compute_line_starts(raw_lines),
  )


def _mask_org(text: str) -> _MaskedDoc:
  """Minimal masker for `.org` files (masks SRC/EXAMPLE blocks only)."""
  raw_lines = tuple(text.splitlines())
  prose: list[str] = []
  flags: list[int] = []
  in_block = False
  for line in raw_lines:
    m = _ORG_BLOCK_RE.match(line)
    kind = m.group(1).upper() if m else ''
    if not in_block and kind == 'BEGIN':
      in_block = is_fence = True
    elif in_block:
      is_fence = True
      if kind == 'END':
        in_block = False
    else:
      is_fence = False
    prose.append(' ' * len(line) if is_fence else line)
    flags.append(_FENCE if is_fence else 0)
  prose_t = tuple(prose)
  return _MaskedDoc(
      text, raw_lines, prose_t, prose_t, tuple(flags),
      (frozenset(),) * len(raw_lines), (), (), _compute_line_starts(raw_lines),
  )


# --- In-process structural & safety checks ---

_SENTENCE_SPLIT_RE = re.compile(r'([.!?]+)(?:\s+|$)')
_ABBREV_END_RE = re.compile(
    r'(?:^|\s)(?:e\.g|i\.e|vs|etc|Dr|Mr|Mrs|Ms|Prof|Inc|Ltd|Jr|Sr|St)\.$',
    re.I,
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
    r'<details(?:\s+[^>]*)?>\s*<summary>', re.I
)
_INLINE_SUMMARY_RE = re.compile(r'<summary>(.*?)</summary>', re.I)
_SUMMARY_FORBIDDEN_RE = re.compile(r'[*`\[<&]')


def _starts_block(line: str) -> bool:
  return bool(
      _ATX_HEADING_RE.match(line)
      or _LIST_ANY_ITEM_RE.match(line)
      or line.lstrip().startswith('>')
  )


def _split_sentence_spans(text: str) -> list[tuple[int, int]]:
  spans: list[tuple[int, int]] = []
  last = 0
  for m in _SENTENCE_SPLIT_RE.finditer(text):
    if m.group(1) == '.' and _ABBREV_END_RE.search(text[last : m.end(1)]):
      continue
    spans.append((last, m.end()))
    last = m.end()
  if last < len(text):
    spans.append((last, len(text)))
  return spans


def _is_emoji_zwj(line: str, idx: int) -> bool:
  """Returns True when a zero-width joiner sits between emoji codepoints."""
  def is_emoji(ch: str) -> bool:
    cp = ord(ch)
    return (
        0x1F000 <= cp <= 0x1FAFF or 0x2600 <= cp <= 0x27BF
        or 0x2300 <= cp <= 0x23FF or 0x2B00 <= cp <= 0x2BFF
        or cp in (0xFE0F, 0x200D)
    )

  left, right = idx - 1, idx + 1
  while left >= 0 and line[left] == '\ufe0f':
    left -= 1
  while right < len(line) and line[right] == '\ufe0f':
    right += 1
  return (
      left >= 0 and right < len(line)
      and is_emoji(line[left]) and is_emoji(line[right])
  )


def _check_backtick_density(
    doc: _MaskedDoc, out: _Collector, cfg: Mapping[str, Any]
) -> None:
  """Checks body-prose inline backtick density and per-sentence crowding."""
  min_words = int(cfg.get('min_words', 20))
  warn_rate = float(cfg.get('warn_per_100w', 1.0))
  error_rate = float(cfg.get('error_per_100w', 2.0))
  max_per_sent = int(cfg.get('max_per_sentence', 3))

  spans_by_line: dict[int, list[_CodeSpan]] = {}
  for sp in doc.code_spans:
    spans_by_line.setdefault(sp.line - 1, []).append(sp)

  eligible: set[int] = set()
  total_words = 0
  body_spans: list[_CodeSpan] = []
  for idx, flg in enumerate(doc.flags):
    dis = doc.disabled_rules[idx]
    if (flg & _DENSITY_SKIP) or '*' in dis or 'backtick-density' in dis:
      continue
    eligible.add(idx)
    total_words += len(_WORD_RE.findall(doc.prose_lines[idx]))
    body_spans.extend(spans_by_line.get(idx, ()))

  if total_words >= min_words and body_spans:
    rate = (len(body_spans) / total_words) * 100.0
    if rate > warn_rate:
      is_err = rate > error_rate
      limit = f'max {error_rate:.1f}' if is_err else f'warn >{warn_rate:.1f}'
      if is_err:
        fix = (
            'Refer to concepts by plain role names and move symbol lists to a '
            'table, footnote, or appendix.'
        )
      else:
        fix = 'Replace routine backticked names with plain prose roles.'
      out.add(
          body_spans[0].line, body_spans[0].col, 'backtick-density',
          f'{rate:.2f}/100w',
          f'Body prose has {len(body_spans)} inline code spans in '
          f'{total_words} words ({rate:.2f}/100w; {limit}).',
          fix, severity='error' if is_err else 'warning',
      )

  blocks: list[list[int]] = []
  cur: list[int] = []
  for idx, line in enumerate(doc.raw_no_comments_lines):
    if idx not in eligible or not line.strip():
      if cur:
        blocks.append(cur)
        cur = []
      continue
    if cur and (_starts_block(line) or _HTML_BLOCK_TAG_RE.match(line)):
      blocks.append(cur)
      cur = []
    cur.append(idx)
  if cur:
    blocks.append(cur)

  for block in blocks:
    b_spans: list[tuple[int, _CodeSpan]] = []
    parts: list[str] = []
    offset = 0
    for idx in block:
      for sp in spans_by_line.get(idx, ()):
        b_spans.append((offset + sp.col - 1, sp))
      lp = doc.prose_lines[idx]
      parts.append(lp)
      offset += len(lp) + 1
    if len(b_spans) < max_per_sent:
      continue
    for s_start, s_end in _split_sentence_spans(' '.join(parts)):
      in_sent = [sp for pos, sp in b_spans if s_start <= pos < s_end]
      if len(in_sent) >= max_per_sent:
        out.add(
            in_sent[0].line, in_sent[0].col, 'backtick-density',
            in_sent[0].content,
            f'Sentence contains {len(in_sent)} inline code spans '
            f'(threshold >= {max_per_sent}).',
            'Summarize in plain prose or move tokens to a table.',
            severity='warning',
        )


def _check_backticked_prose(
    doc: _MaskedDoc, out: _Collector, profile: str, config: Mapping[str, Any]
) -> None:
  """Flags inline code spans whose entire content matches plain-prose terms."""
  raw_entries = config.get('backticked_prose_patterns', ())
  if not isinstance(raw_entries, Sequence) or not raw_entries:
    return
  d_msg = 'Avoid backticking plain prose token.'
  d_fix = 'Remove backticks around the plain prose term.'
  compiled: list[tuple[re.Pattern[str], str, str, Severity, bool]] = []
  for entry in raw_entries:
    if isinstance(entry, str):
      compiled.append((re.compile(entry), d_msg, d_fix, 'warning', False))
    elif isinstance(entry, Mapping):
      profs, pat = entry.get('profiles'), entry.get('pattern')
      if (
          (profs and profile not in profs)
          or not isinstance(pat, str) or not pat
      ):
        continue
      compiled.append((
          re.compile(pat, re.I if entry.get('ignorecase', False) else 0),
          str(entry.get('message', d_msg)), str(entry.get('fix', d_fix)),
          _normalize_severity(str(entry.get('severity', 'warning'))),
          bool(entry.get('non_overridable', False)),
      ))
  for sp in doc.code_spans:
    stripped = sp.content.strip()
    if (doc.flags[sp.line - 1] & _FOR_AGENTS) or not stripped:
      continue
    for regex, msg, fix, sev, non_ov in compiled:
      if regex.fullmatch(stripped):
        out.add(
            sp.line, sp.col, 'backticked-prose', sp.content, msg, fix,
            severity=sev, non_overridable=non_ov,
        )
        break


def _check_em_dash(
    doc: _MaskedDoc, out: _Collector, *, unicode_only: bool = False
) -> None:
  """Flags Unicode em-dashes and unspaced ASCII `---` in masked prose."""
  blob = '\n'.join(doc.prose_lines)
  checks = [(
      '\u2014', _UNICODE_EM_DASH_RE,
      'Unicode em-dash (U+2014) is disallowed in prose.',
      'Use commas, parentheses, or a spaced ASCII " --- ".',
  )]
  if not unicode_only:
    checks.append((
        '---', _UNSPACED_ASCII_EM_DASH_RE,
        'ASCII em-dash "---" must have spaces on both sides.',
        'Add spaces around "---" or rephrase with punctuation.',
    ))
  for needle, regex, msg, fix in checks:
    if needle in blob:
      for m in regex.finditer(blob):
        ln, col = _offset_to_line_col(doc.line_starts, m.start())
        out.add(ln, col, 'em-dash', m.group(0), msg, fix)


def _check_typography(
    doc: _MaskedDoc, out: _Collector, *, is_org: bool = False
) -> None:
  """Flags invisible Unicode, curly quotes, raw LaTeX, and decorative emojis."""
  has_bom = doc.raw_text.startswith('\ufeff')
  if has_bom:
    out.add(
        1, 1, 'typography', 'U+FEFF',
        'Unexpected UTF-8 BOM (U+FEFF) at start of document.',
        'Remove the leading byte-order mark.',
    )

  blob = '\n'.join(doc.prose_lines)
  for m in _INVISIBLE_UNICODE_RE.finditer(blob):
    ch = m.group(0)
    ln, col = _offset_to_line_col(doc.line_starts, m.start())
    if (has_bom and ln == 1 and col == 1 and ch == '\ufeff') or (
        ch == '\u200d' and _is_emoji_zwj(doc.prose_lines[ln - 1], col - 1)
    ):
      continue
    hx = f'U+{ord(ch):04X}'
    out.add(
        ln, col, 'typography', hx,
        f'Invisible or non-standard Unicode character {hx}.',
        'Replace with a standard ASCII space or delete it.',
    )
  if is_org:
    return

  for m in _CURLY_QUOTE_RE.finditer(blob):
    ln, col = _offset_to_line_col(doc.line_starts, m.start())
    out.add(
        ln, col, 'typography', m.group(0),
        'Curly quotation mark found in prose.',
        'Replace with a straight ASCII quote.',
    )
  if '\\' in blob:
    for m in _LATEX_CMD_RE.finditer(blob):
      ln, col = _offset_to_line_col(doc.line_starts, m.start())
      tok = m.group(0)
      out.add(
          ln, col, 'typography', tok,
          f'Raw LaTeX command "{tok}" found in prose.',
          'Write the math symbol or phrase in plain prose.',
      )

  block_math: list[int] = []
  has_dollars = '$$' in blob
  for idx, line in enumerate(doc.prose_lines):
    if has_dollars and '$$' in line:
      if line.strip(' \t') == '$$':
        block_math.append(idx)
      else:
        for m in _INLINE_DISPLAY_MATH_RE.finditer(line):
          out.add(
              idx + 1, m.start() + 1, 'typography', m.group(0)[:40],
              'Raw LaTeX display math ($$...$$) found in prose.',
              'Write the expression in plain text or a fenced block.',
          )
    if not (doc.flags[idx] & (_TABLE | _CODE_OR_FM)):
      if emoji := _LEAD_EMOJI_RE.match(line):
        out.add(
            idx + 1, emoji.start(1) + 1, 'typography', emoji.group(1),
            'Avoid decorative leading emojis on headings or lists.',
            'Remove the decorative leading emoji.', severity='warning',
        )

  for i in range(0, len(block_math) - 1, 2):
    ln_idx = block_math[i]
    out.add(
        ln_idx + 1, doc.prose_lines[ln_idx].find('$$') + 1, 'typography', '$$',
        'Raw LaTeX display math block ($$...$$) found in prose.',
        'Write the formula in plain prose or a code block.',
    )


def _check_bold_colon_wall(
    doc: _MaskedDoc, out: _Collector, cfg: Mapping[str, Any]
) -> None:
  """Flags unordered `- **Label:**` walls and whole-paragraph bolding."""
  err_run = int(cfg.get('error_consecutive', 4))
  warn_min = int(cfg.get('warn_min_list_items', 4))
  warn_ratio = float(cfg.get('warn_ratio', 0.5))
  n = len(doc.raw_lines)
  cur_list: list[tuple[int, bool]] = []

  def flush_list() -> None:
    if not cur_list:
      return
    max_run = run = 0
    max_start = run_start = -1
    bold_lines: list[int] = []
    for ln_idx, is_bold in cur_list:
      if is_bold:
        bold_lines.append(ln_idx)
        run_start = ln_idx if run == 0 else run_start
        run += 1
        if run > max_run:
          max_run, max_start = run, run_start
      else:
        run = 0
    total = len(cur_list)
    if max_run >= err_run:
      out.add(
          max_start + 1, 1, 'bold-colon-wall',
          doc.raw_lines[max_start].strip()[:40],
          f'Found {max_run} consecutive unordered bold-lead bullets '
          f'(threshold >= {err_run}).',
          'Convert to connected prose, a table, or plain bullets.',
      )
    elif total >= warn_min and (len(bold_lines) / total) > warn_ratio:
      first = bold_lines[0]
      out.add(
          first + 1, 1, 'bold-colon-wall', doc.raw_lines[first].strip()[:40],
          f'{len(bold_lines)} of {total} unordered list items use '
          'bold-colon leads.',
          'Use plain unbolded bullets or connected prose.', severity='warning',
      )
    cur_list.clear()

  for idx, line in enumerate(doc.raw_no_comments_lines):
    if doc.flags[idx] & _WALL_SKIP:
      flush_list()
    elif _UNORDERED_ITEM_RE.match(line):
      cur_list.append((idx, bool(_BOLD_COLON_ITEM_RE.match(line))))
    elif not line.strip():
      look = _next_nonblank(doc.raw_no_comments_lines, idx + 1)
      if not (
          look < n and not (doc.flags[look] & (_TOP_META | _FENCE))
          and _UNORDERED_ITEM_RE.match(doc.raw_no_comments_lines[look])
      ):
        flush_list()
    elif not (cur_list and line.startswith((' ', '\t'))):
      flush_list()
  flush_list()

  if not cfg.get('warn_whole_paragraph', True):
    return
  para: list[int] = []

  def flush_para() -> None:
    if not para:
      return
    joined = ' '.join(doc.raw_no_comments_lines[i].strip() for i in para)
    if any(
        len(joined) > 4 and joined.startswith(mk) and joined.endswith(mk)
        and mk not in joined[2:-2] and len(_WORD_RE.findall(joined[2:-2])) >= 3
        for mk in ('**', '__')
    ):
      out.add(
          para[0] + 1, 1, 'bold-colon-wall', joined[:40],
          'Entire paragraph is wrapped in bold formatting.',
          'Remove paragraph-wide bolding; use plain prose or a heading.',
          severity='warning',
      )
    para.clear()

  for idx, line in enumerate(doc.raw_no_comments_lines):
    if (
        not line.strip() or (doc.flags[idx] & _WALL_SKIP)
        or (idx + 1 < n and (doc.flags[idx + 1] & _SETEXT))
        or _starts_block(line) or _HTML_BLOCK_TAG_RE.match(line)
        or _LINK_DEF_RE.match(line)
    ):
      flush_para()
    else:
      para.append(idx)
  flush_para()


def _check_footnote_integrity(
    doc: _MaskedDoc, out: _Collector, cfg: Mapping[str, Any]
) -> None:
  """Validates footnote references and definitions, or bans them by profile."""
  defs: dict[str, list[tuple[int, int]]] = {}
  body_refs: dict[str, list[tuple[int, int]]] = {}
  all_refs: dict[str, list[tuple[int, int]]] = {}
  for idx, flg in enumerate(doc.flags):
    if flg & _CODE_OR_FM:
      continue
    if def_m := _FOOTNOTE_DEF_RE.match(doc.raw_no_comments_lines[idx]):
      defs.setdefault(def_m.group(1), []).append((idx + 1, def_m.start(1) - 1))
    for ref_m in _FOOTNOTE_REF_RE.finditer(doc.prose_lines[idx]):
      fid, pos = ref_m.group(1), (idx + 1, ref_m.start() + 1)
      all_refs.setdefault(fid, []).append(pos)
      if not (flg & _FOOTNOTE):
        body_refs.setdefault(fid, []).append(pos)

  def emit(
      fid: str, positions: Sequence[tuple[int, int]],
      suffix: str, msg: str, fix: str,
  ) -> None:
    tok = f'[^{fid}]{suffix}'
    for ln, col in positions:
      out.add(ln, col, 'footnote-integrity', tok, msg, fix)

  if cfg.get('ban_all', False):
    for fid, pos_list in all_refs.items():
      emit(
          fid, pos_list, '',
          f'Markdown footnote reference "[^{fid}]" is not supported on this '
          'surface.',
          'Inline the note directly or move details into a section.',
      )
    for fid, pos_list in defs.items():
      emit(
          fid, pos_list, ':',
          f'Markdown footnote definition "[^{fid}]:" is disallowed on this '
          'surface.',
          'Remove the footnote definition and inline the context.',
      )
    return

  for fid, pos_list in body_refs.items():
    emit(
        fid, pos_list[1:], '',
        f'Duplicate footnote reference "[^{fid}]" in body.',
        'Use a unique footnote ID or cite the point once.',
    )
  for fid, pos_list in defs.items():
    emit(
        fid, pos_list[1:], ':',
        f'Duplicate footnote definition "[^{fid}]:".',
        'Remove or merge the duplicate footnote definition.',
    )
  for fid, pos_list in all_refs.items():
    if fid not in defs:
      emit(
          fid, pos_list, '',
          f'Footnote reference "[^{fid}]" has no definition.',
          f'Add a "[^{fid}]:" definition or remove the reference.',
      )
  for fid, pos_list in defs.items():
    if fid not in all_refs:
      emit(
          fid, pos_list[:1], ':',
          f'Orphaned footnote definition "[^{fid}]:" is never cited.',
          f'Reference "[^{fid}]" in the document or delete it.',
      )


def _check_details_layer(
    doc: _MaskedDoc, out: _Collector, cfg: Mapping[str, Any]
) -> None:
  """Checks `<details>` spacing, `<summary>` plain text, and above-fold cap."""
  max_bt = int(cfg.get('max_backticks_per_paragraph_above_details', 1))
  n = len(doc.raw_lines)

  def check_summary(line_no: int, col: int, text: str) -> None:
    if _SUMMARY_FORBIDDEN_RE.search(text):
      out.add(
          line_no, col, 'details-layer', text[:40],
          '<summary> must be plain text without Markdown, HTML, or entities.',
          'Use plain words inside <summary>...</summary>.',
      )

  for idx, line in enumerate(doc.raw_no_comments_lines):
    if doc.flags[idx] & _CODE_OR_FM:
      continue
    if _DETAILS_INLINE_SUMMARY_RE.search(line):
      out.add(
          idx + 1, 1, 'details-layer', line.strip()[:40],
          '<details> and <summary> must be on separate lines with a blank '
          'line between them.',
          'Put <details> and <summary> on their own lines with blanks.',
      )
      if m := _INLINE_SUMMARY_RE.search(line):
        check_summary(idx + 1, m.start(1) + 1, m.group(1))
      continue

    stripped, tag = line.strip(), ''
    if _DETAILS_OPEN_RE.fullmatch(stripped):
      tag = '<details>'
    elif _DETAILS_CLOSE_RE.fullmatch(stripped):
      tag = '</details>'
    elif _INLINE_SUMMARY_RE.fullmatch(stripped):
      tag = '<summary>'
      if m := _INLINE_SUMMARY_RE.search(line):
        check_summary(idx + 1, m.start(1) + 1, m.group(1))
    if tag:
      for side, neighbor in (('before', idx - 1), ('after', idx + 1)):
        if 0 <= neighbor < n and doc.raw_lines[neighbor].strip():
          out.add(
              idx + 1, 1, 'details-layer', stripped[:40],
              f'Missing blank line immediately {side} {tag}.',
              f'Insert a blank line {side} {tag}.',
          )

  spans_by_line: dict[int, list[_CodeSpan]] = {}
  for sp in doc.code_spans:
    if not (doc.flags[sp.line - 1] & (_DETAILS | _TABLE)):
      spans_by_line.setdefault(sp.line - 1, []).append(sp)

  para_spans: list[_CodeSpan] = []

  def flush_para() -> None:
    if len(para_spans) > max_bt:
      bad = para_spans[max_bt]
      out.add(
          bad.line, bad.col, 'details-layer', bad.content,
          f'Paragraph above <details> has {len(para_spans)} inline code '
          f'spans (max {max_bt}).',
          'Use plain prose above <details> and move symbols inside.',
      )
    para_spans.clear()

  for idx, line in enumerate(doc.raw_no_comments_lines):
    if (
        (doc.flags[idx] & _DETAILS_CAP_SKIP) or not line.strip()
        or _HTML_BLOCK_TAG_RE.match(line)
    ):
      flush_para()
      continue
    if _starts_block(line):
      flush_para()
    para_spans.extend(spans_by_line.get(idx, ()))
  flush_para()


def _collect_cl_list(
    config: Mapping[str, Any], profile_cfg: Mapping[str, Any], key: str
) -> tuple[str, ...]:
  """Collects deduplicated string values for a CL-hygiene list setting."""
  cl_cfg = profile_cfg.get('cl_hygiene', {})
  sources = (
      config.get(key, ()),
      profile_cfg.get(key, ()),
      cl_cfg.get(key, ()) if isinstance(cl_cfg, Mapping) else (),
  )
  seen: dict[str, None] = {}
  for src in sources:
    if not isinstance(src, Sequence) or isinstance(src, str):
      continue
    for item in src:
      text = str(item)
      if text:
        seen[text] = None
  return tuple(seen)


def _cl_footer_sets(
    raw_lines: Sequence[str], ignore_prefixes: Sequence[str]
) -> tuple[set[int], set[int]]:
  """Returns `(ignored_trailer_indices, final_footer_tag_indices)`."""
  n = len(raw_lines)
  ignored: set[int] = set()
  if ignore_prefixes:
    prefixes = tuple(ignore_prefixes)
    idx = 0
    while idx < n:
      if not raw_lines[idx].lstrip().startswith(prefixes):
        idx += 1
        continue
      ignored.add(idx)
      idx += 1
      while idx < n:
        nxt = raw_lines[idx]
        if (
            not nxt.strip()
            or _FOOTER_TAG_RE.match(nxt.strip())
            or not (
                nxt.startswith((' ', '\t'))
                or nxt.lstrip().startswith(prefixes)
            )
        ):
          break
        ignored.add(idx)
        idx += 1

  idx = n - 1
  while idx >= 0 and (not raw_lines[idx].strip() or idx in ignored):
    idx -= 1
  footers: set[int] = set()
  while idx >= 0:
    if idx in ignored:
      idx -= 1
      continue
    s = raw_lines[idx].strip()
    if not s or not _FOOTER_TAG_RE.match(s):
      break
    footers.add(idx)
    idx -= 1
  return ignored, footers


def _check_cl_hygiene(
    doc: _MaskedDoc, out: _Collector, cfg: Mapping[str, Any],
    profile_cfg: Mapping[str, Any], config: Mapping[str, Any],
) -> None:
  """Checks CL description subject, headers, bullets, Markdown tag, footers."""
  if not doc.raw_lines:
    return
  max_subj = int(cfg.get('max_subject_len', 72))
  banned = {str(h).strip().lower() for h in cfg.get('banned_headers', ())}
  md_tag = str(cfg.get('require_markdown_tag', 'MARKDOWN=true'))
  ignore_pfx = _collect_cl_list(config, profile_cfg, 'footer_ignore_prefixes')
  req_tags = _collect_cl_list(config, profile_cfg, 'required_final_footer_tags')

  # 1. Subject line (line 1).
  if subject := doc.raw_lines[0].rstrip():
    if (bt_pos := subject.find('`')) != -1:
      out.add(
          1, bt_pos + 1, 'cl-hygiene', '`',
          'Subject line must be plain text without backticks.',
          'Remove backticks from line 1.',
      )
    if subject.endswith('.'):
      out.add(
          1, len(subject), 'cl-hygiene', '.',
          'Subject line must not end with a trailing period.',
          'Drop the trailing period on line 1.',
      )
    if len(subject) > max_subj:
      out.add(
          1, max_subj + 1, 'cl-hygiene', subject[max_subj:],
          f'Subject line is {len(subject)} characters (max {max_subj}).',
          f'Shorten line 1 to <= {max_subj} characters.', severity='warning',
      )

  ignored, footers = _cl_footer_sets(doc.raw_lines, ignore_pfx)
  excluded = ignored | footers

  # 2. Banned headers and nested bullets.
  base_indent: int | None = None
  for idx, line in enumerate(doc.raw_no_comments_lines):
    stripped = line.strip()
    if (
        (doc.flags[idx] & (_CODE_OR_FM | _DETAILS))
        or idx in excluded or not stripped
    ):
      base_indent = None
      continue
    atx = _ATX_HEADING_RE.match(line)
    cand = atx.group(2).strip() if atx else stripped
    if len(cand) > 4 and cand.startswith('**') and cand.endswith('**'):
      cand = cand[2:-2].strip()
    if cand.lower() in banned:
      out.add(
          idx + 1, 1, 'cl-hygiene', stripped,
          f'Avoid boilerplate CL section header "{stripped}".',
          'State the motivation and behavior directly in prose.',
      )
    if item := _LIST_ANY_ITEM_RE.match(line):
      indent = len(item.group(1).replace('\t', '  '))
      nested = indent >= 2 if base_indent is None else indent > base_indent
      base_indent = indent if base_indent is None else base_indent
      if nested:
        out.add(
            idx + 1, 1, 'cl-hygiene', stripped[:40],
            'Nested bullets are disallowed in CL descriptions.',
            'Flatten to a single bullet level or separate paragraphs.',
        )
    elif not line.startswith((' ', '\t')):
      base_indent = None

  # 3. Require MARKDOWN=true when Markdown syntax appears in the body.
  md_lines = [
      *(i + 1 for i, f in enumerate(doc.flags)
        if i not in excluded and (f & (_FENCE | _TABLE | _DETAILS))),
      *(sp.line for sp in doc.code_spans if sp.line - 1 not in excluded),
      *(d.line for d in doc.link_dests
        if d.is_markdown_link and d.line - 1 not in excluded),
  ]
  footer_vals = {doc.raw_lines[i].strip() for i in footers}
  if md_lines and md_tag not in footer_vals:
    out.add(
        min(md_lines), 1, 'cl-hygiene', md_tag,
        f'Markdown formatting requires "{md_tag}" in the footer block.',
        f'Add "{md_tag}" to the CL description footer.',
    )

  # 4. Overlay-configured required final footer tags.
  if req_tags:
    last_nb = len(doc.raw_lines)
    while last_nb > 1 and not doc.raw_lines[last_nb - 1].strip():
      last_nb -= 1
    for tag in req_tags:
      if tag not in footer_vals:
        out.add(
            last_nb, 1, 'cl-hygiene', tag,
            f'Missing required final footer tag "{tag}" at bottom of CL '
            'description.',
            f'Place "{tag}" in the final footer tag block.',
        )


def _build_scoped_text(doc: _MaskedDoc, scope: str) -> str:
  """Builds line-aligned text masked to the requested pattern scope."""
  if scope == 'raw':
    return '\n'.join(doc.raw_lines)
  lines = (
      doc.prose_lines if scope.endswith('prose') else doc.raw_no_comments_lines
  )
  mask_bit = (
      _DETAILS if scope.startswith('above_details')
      else _FOR_AGENTS if scope.startswith('non_for_agents')
      else 0
  )
  if mask_bit:
    return '\n'.join(
        ' ' * len(ln) if (flg & mask_bit) else ln
        for ln, flg in zip(lines, doc.flags)
    )
  return '\n'.join(lines)


def _run_pattern_entries(
    doc: _MaskedDoc, out: _Collector, profile: str, entries: Sequence[Any], *,
    default_rule: str, default_scope: str,
    default_profiles: Sequence[str] | None, safety_only: bool, is_org: bool,
) -> None:
  """Evaluates data-driven regex rule entries against zone-scoped doc views."""
  scope_cache: dict[str, str] = {}
  for raw_entry in entries:
    entry = {'pattern': raw_entry} if isinstance(raw_entry, str) else raw_entry
    if not isinstance(entry, Mapping):
      continue
    pat = entry.get('pattern')
    if not isinstance(pat, str) or not pat:
      continue
    rule = str(entry.get('rule', default_rule))
    msg = str(entry.get('message', f'Disallowed pattern ({rule}).'))
    fix = str(entry.get('fix', ''))
    sev = _normalize_severity(str(entry.get('severity', 'error')))
    non_ov = bool(entry.get('non_overridable', True))
    scope = str(entry.get('scope', default_scope))
    raw_p = entry.get('profiles')
    profiles = (
        tuple(str(p) for p in raw_p)
        if isinstance(raw_p, Sequence) and not isinstance(raw_p, str)
        else default_profiles
    )
    ignorecase = bool(entry.get('ignorecase', True))
    multiline = bool(entry.get('multiline', False))

    if (
        (safety_only and not non_ov)
        or (profiles and profile not in profiles)
        or (is_org and scope not in ('raw', 'raw_and_urls'))
    ):
      continue
    if scope not in scope_cache:
      scope_cache[scope] = _build_scoped_text(doc, scope)
    re_flags = (re.I if ignorecase else 0) | (re.M if multiline else 0)
    for m in re.compile(pat, re_flags).finditer(scope_cache[scope]):
      ln, col = _offset_to_line_col(doc.line_starts, m.start())
      out.add(
          ln, col, rule, m.group(0)[:60], msg, fix,
          severity=sev, non_overridable=non_ov,
      )


def _check_shortlink_collisions(
    doc: _MaskedDoc, out: _Collector, profile: str, config: Mapping[str, Any],
    *, safety_only: bool,
) -> None:
  """Flags unbackticked relative paths colliding with shortlink prefixes."""
  raw_prefixes = config.get('shortlink_collision_prefixes', ())
  non_ov = bool(config.get('shortlink_collision_non_overridable', False))
  raw_profiles = config.get('shortlink_collision_profiles', ('bug',))
  if (
      not isinstance(raw_prefixes, Sequence) or not raw_prefixes
      or (safety_only and not non_ov)
      or (raw_profiles and profile not in raw_profiles)
  ):
    return
  cleaned = [
      re.escape(p) for r in raw_prefixes if (p := str(r).strip().rstrip('/'))
  ]
  if not cleaned:
    return
  sev = _normalize_severity(
      str(config.get('shortlink_collision_severity', 'error'))
  )
  pattern = re.compile(
      r'(?<![/\w.])(?:'
      + '|'.join(cleaned)
      + r')/(?:[A-Za-z0-9._-]+/(?:[A-Za-z0-9._/-]*[A-Za-z0-9_/-])?|'
      r'[A-Za-z0-9._-]+\.[A-Za-z0-9]+)'
  )
  for idx, line in enumerate(doc.prose_lines):
    for m in pattern.finditer(line):
      tok = m.group(0)
      out.add(
          idx + 1, m.start() + 1, 'shortlink-collisions', tok,
          f'Unbackticked path "{tok}" collides with an auto-linked '
          'shortlink prefix.',
          f'Wrap `{tok}` in backticks or move it inside <details>.',
          severity=sev, non_overridable=non_ov,
      )


def _run_structural(
    doc: _MaskedDoc, filename: str, profile: str, config: Mapping[str, Any],
    *, safety_only: bool, is_org: bool,
) -> list[Finding]:
  """Runs the in-process Python structural and safety checks."""
  out = _Collector(filename)
  _run_pattern_entries(
      doc, out, profile, config.get('safety_patterns', ()),
      default_rule='safety-pattern', default_scope='raw',
      default_profiles=None, safety_only=safety_only, is_org=is_org,
  )
  _run_pattern_entries(
      doc, out, profile, config.get('dismissive_triage_patterns', ()),
      default_rule='dismissive-triage', default_scope='above_details_prose',
      default_profiles=('bug',), safety_only=safety_only, is_org=is_org,
  )
  if not is_org:
    _check_shortlink_collisions(
        doc, out, profile, config, safety_only=safety_only
    )
  if safety_only:
    return out.findings
  if is_org:
    _check_em_dash(doc, out, unicode_only=True)
    _check_typography(doc, out, is_org=True)
    return out.findings

  profile_cfg = config.get('profiles', {}).get(profile, {})
  _check_backticked_prose(doc, out, profile, config)
  _check_em_dash(doc, out, unicode_only=False)
  _check_typography(doc, out, is_org=False)
  for key, fn in (
      ('backtick_density', _check_backtick_density),
      ('bold_colon_wall', _check_bold_colon_wall),
      ('footnote_integrity', _check_footnote_integrity),
      ('details_layer', _check_details_layer),
  ):
    sec = profile_cfg.get(key)
    if isinstance(sec, Mapping) and sec.get('enabled', False):
      fn(doc, out, sec)
  cl_sec = profile_cfg.get('cl_hygiene')
  if isinstance(cl_sec, Mapping) and cl_sec.get('enabled', False):
    _check_cl_hygiene(doc, out, cl_sec, profile_cfg, config)
  return out.findings


# --- Vale backend (lazy stdlib imports for fast --no-vale / --safety-only) ---


def _resolve_vale_binary(vale_bin: str | None) -> str | None:
  def is_exec(path: str) -> bool:
    return os.path.isfile(path) and os.access(path, os.X_OK)

  if vale_bin is not None:
    return vale_bin if is_exec(vale_bin) else None
  import shutil  # pylint: disable=g-import-not-at-top

  if found := shutil.which('vale'):
    return found
  fallback = os.path.expanduser(os.path.join('~', '.local', 'bin', 'vale'))
  return fallback if is_exec(fallback) else None


def _link_vocab_dirs(
    dest_root: str, base_styles_dir: str, overlay: str | None
) -> list[str]:
  """Symlinks available Vale vocabularies and returns active vocab names."""
  names: list[str] = []

  def add(name: str, src: str) -> None:
    if name not in names and os.path.isdir(src):
      os.makedirs(dest_root, exist_ok=True)
      os.symlink(os.path.realpath(src), os.path.join(dest_root, name))
      names.append(name)

  def add_subdirs(parent: str) -> None:
    for entry in sorted(os.listdir(parent)):
      add(entry, os.path.join(parent, entry))

  if overlay is not None:
    for dirname in ('vocab', 'Vocab'):
      cand = os.path.join(overlay, 'vale_styles', dirname)
      if not os.path.isdir(cand):
        continue
      if os.path.isfile(os.path.join(cand, 'accept.txt')) or os.path.isfile(
          os.path.join(cand, 'reject.txt')
      ):
        add('work', cand)
      add_subdirs(cand)

  base_vocab = os.path.join(
      os.path.dirname(base_styles_dir), 'config', 'vocabularies'
  )
  if os.path.isdir(base_vocab):
    add_subdirs(base_vocab)
  return names


def _parse_vale_json(raw_stdout: str, filename: str) -> list[Finding] | None:
  """Parses Vale `--output=JSON` stdout into normalized `Finding` objects."""
  text = raw_stdout.strip()
  if not text:
    return []
  try:
    payload = json.loads(text)
  except json.JSONDecodeError:
    return None
  if not isinstance(payload, dict):
    return None

  findings: list[Finding] = []
  for alerts in payload.values():
    if not isinstance(alerts, list):
      continue
    for alert in alerts:
      if not isinstance(alert, dict):
        continue
      span = alert.get('Span')
      col = (
          int(span[0])
          if isinstance(span, list) and span and isinstance(span[0], int)
          else 1
      )
      action = alert.get('Action')
      params = action.get('Params') if isinstance(action, dict) else None
      fix = (
          f"Consider '{params[0]}'."
          if isinstance(params, list) and params else ''
      )
      sev = _VALE_SEVERITY_MAP.get(
          str(alert.get('Severity', 'warning')).lower(), 'warning'
      )
      findings.append(
          Finding(
              filename, max(1, int(alert.get('Line', 1))), max(1, col),
              str(alert.get('Check', 'vale')), sev, 'vale',
              str(alert.get('Match', '')), str(alert.get('Message', '')), fix,
          )
      )
  return findings


def _run_vale(
    doc: _MaskedDoc, filename: str, ctx: _RunConfig, *, is_org: bool
) -> tuple[list[Finding], str | None]:
  """Runs Vale in an ephemeral config dir and normalizes JSON alerts."""
  if (resolved_bin := _resolve_vale_binary(ctx.vale_bin)) is None:
    return ([], 'binary_not_found')

  style_candidates = (
      os.path.join(ctx.base_dir, 'vale_styles', 'cashpw'),
      os.path.normpath(
          os.path.join(ctx.base_dir, '..', '..', 'vale', 'styles', 'cashpw')
      ),
      os.path.expanduser(
          os.path.join('~', '.config', 'vale', 'styles', 'cashpw')
      ),
  )
  base_styles = next(
      (os.path.realpath(c) for c in style_candidates if os.path.isdir(c)), None
  )
  if base_styles is None:
    return ([], 'styles_not_found')

  import subprocess  # pylint: disable=g-import-not-at-top
  import tempfile  # pylint: disable=g-import-not-at-top

  profile_cfg = ctx.config.get('profiles', {}).get(ctx.profile, {})
  extra = list(profile_cfg.get('vale_disabled_rules', ()))
  if ctx.profile == 'cl-desc':
    extra.extend(('cashpw.Acronyms', 'cashpw.Headings'))
  disabled = list(
      dict.fromkeys(['cashpw.EmDash', *(str(r) for r in extra if r)])
  )

  if ctx.profile == 'cl-desc' and not is_org:
    pfx = _collect_cl_list(ctx.config, profile_cfg, 'footer_ignore_prefixes')
    ignored, footers = _cl_footer_sets(doc.raw_lines, pfx)
    excluded = ignored | footers
    vale_input = '\n'.join(
        '' if (i in excluded or (doc.flags[i] & _DETAILS)
               or _FOOTER_TAG_RE.match(line.strip())) else line
        for i, line in enumerate(doc.raw_lines)
    )
  else:
    vale_input = doc.raw_text

  with tempfile.TemporaryDirectory(prefix='lint_prose_vale_') as tmp_dir:
    styles_dir = os.path.join(tmp_dir, 'styles')
    os.makedirs(styles_dir)
    os.symlink(base_styles, os.path.join(styles_dir, 'cashpw'))
    enabled_styles = ['cashpw']
    if ctx.overlay is not None:
      work_styles = os.path.join(ctx.overlay, 'vale_styles', 'work')
      if os.path.isdir(work_styles):
        os.symlink(
            os.path.realpath(work_styles), os.path.join(styles_dir, 'work')
        )
        enabled_styles.append('work')

    vocabs = _link_vocab_dirs(
        os.path.join(styles_dir, 'config', 'vocabularies'),
        base_styles, ctx.overlay,
    )
    ini_lines = ['StylesPath = styles', 'MinAlertLevel = suggestion']
    if vocabs:
      ini_lines.append(f'Vocab = {", ".join(vocabs)}')
    ini_lines.extend([
        '', '[*]', f'BasedOnStyles = {", ".join(enabled_styles)}',
        *(f'{rule} = NO' for rule in disabled),
    ])
    ini_path = os.path.join(tmp_dir, '.vale.ini')
    with open(ini_path, 'w', encoding='utf-8') as f:
      f.write('\n'.join(ini_lines) + '\n')

    env = {k: v for k, v in os.environ.items() if k not in _VALE_ENV_STRIP}
    cmd = [
        resolved_bin, f'--config={ini_path}', '--no-global', '--no-exit',
        f'--ext={".org" if is_org else ".md"}', '--output=JSON',
    ]
    try:
      proc = subprocess.run(
          cmd, input=vale_input, text=True, capture_output=True,
          env=env, timeout=ctx.vale_timeout, check=False,
      )
    except subprocess.TimeoutExpired:
      return ([], 'timeout')
    except OSError:
      return ([], 'execution_error')

  if proc.returncode != 0:
    return ([], 'execution_error')
  parsed = _parse_vale_json(proc.stdout, filename)
  return ([], 'execution_error') if parsed is None else (parsed, None)


# --- Orchestration, output formatting, and CLI ---


def _filter_suppressed(
    findings: Sequence[Finding], doc: _MaskedDoc
) -> list[Finding]:
  """Filters overridable findings suppressed by inline disable/keep comments."""
  if not doc.flags:
    return list(findings)
  max_idx = len(doc.flags) - 1
  kept: list[Finding] = []
  for f in findings:
    if f.non_overridable:
      kept.append(f)
      continue
    idx = max(0, min(f.line - 1, max_idx))
    dis = doc.disabled_rules[idx]
    if not (
        (f.backend == 'vale' and (doc.flags[idx] & _VALE_OFF))
        or '*' in dis or f.rule.lower() in dis
    ):
      kept.append(f)
  return kept


def _prepare_config(
    profile: str, overlay_dir: str | None
) -> tuple[str | None, dict[str, Any]]:
  if profile not in SUPPORTED_PROFILES:
    raise ValueError(
        f'Unknown profile {profile!r}; expected one of '
        f'{sorted(SUPPORTED_PROFILES)}'
    )
  overlay = _resolve_overlay_dir(overlay_dir, _BASE_DIR)
  return overlay, _load_config_resolved(_BASE_DIR, overlay)


def _lint_one(
    text: str, filename: str, ctx: _RunConfig
) -> tuple[list[Finding], list[str], dict[str, str]]:
  """Runs structural checks and optional Vale checks on a single document."""
  is_org = filename.lower().endswith('.org')
  doc = _mask_org(text) if is_org else _mask_markdown(text)
  backends = ['structural']
  skipped: dict[str, str] = {}
  findings = _run_structural(
      doc, filename, ctx.profile, ctx.config,
      safety_only=ctx.safety_only, is_org=is_org,
  )
  if ctx.use_vale and not ctx.safety_only:
    vale_findings, skip_reason = _run_vale(doc, filename, ctx, is_org=is_org)
    if skip_reason is not None:
      skipped['vale'] = skip_reason
    else:
      backends.append('vale')
      findings.extend(vale_findings)
  return _filter_suppressed(findings, doc), backends, skipped


def _make_result(
    ctx: _RunConfig, findings: Sequence[Finding],
    backends: Sequence[str], skipped: Mapping[str, str],
) -> LintResult:
  """Sorts findings and builds an immutable `LintResult`."""
  sorted_f = tuple(
      sorted(
          findings,
          key=lambda f: (
              f.file, f.line, f.col,
              _SEVERITY_ORDER.get(f.severity, 9), f.rule, f.message,
          ),
      )
  )
  bad = ('error', 'warning') if ctx.strict else ('error',)
  return LintResult(
      profile=ctx.profile,
      backends=tuple(backends),
      skipped_backends=types.MappingProxyType(dict(skipped)),
      findings=sorted_f,
      ok=not any(f.severity in bad for f in sorted_f),
  )


def lint_text(
    text: str, *, filename: str = '<stdin>', profile: str = 'human-doc',
    strict: bool = False, safety_only: bool = False, use_vale: bool = True,
    overlay_dir: str | None = None, vale_bin: str | None = None,
    vale_timeout: float = DEFAULT_VALE_TIMEOUT_S,
) -> LintResult:
  """Lints a single text buffer using structural, safety, and Vale checks."""
  overlay, cfg = _prepare_config(profile, overlay_dir)
  ctx = _RunConfig(
      profile, strict, safety_only, use_vale, _BASE_DIR, overlay, cfg,
      vale_bin, vale_timeout,
  )
  findings, backends, skipped = _lint_one(text, filename, ctx)
  return _make_result(ctx, findings, backends, skipped)


def lint_files(
    paths: Sequence[str], *, profile: str = 'human-doc',
    strict: bool = False, safety_only: bool = False, use_vale: bool = True,
    overlay_dir: str | None = None, vale_bin: str | None = None,
    vale_timeout: float = DEFAULT_VALE_TIMEOUT_S,
) -> LintResult:
  """Lints one or more file paths (`-` reads standard input)."""
  overlay, cfg = _prepare_config(profile, overlay_dir)
  inputs: list[tuple[str, str]] = []
  for path in paths or ('-',):
    if path == '-':
      inputs.append(('<stdin>', sys.stdin.read()))
    else:
      with open(path, encoding='utf-8') as f:
        inputs.append((path, f.read()))

  ctx = _RunConfig(
      profile, strict, safety_only, use_vale, _BASE_DIR, overlay, cfg,
      vale_bin, vale_timeout,
  )
  all_findings: list[Finding] = []
  backends: list[str] = []
  skipped: dict[str, str] = {}
  for name, text in inputs:
    findings, file_backends, file_skipped = _lint_one(text, name, ctx)
    for b in file_backends:
      if b not in backends:
        backends.append(b)
    skipped.update(file_skipped)
    all_findings.extend(findings)
  return _make_result(ctx, all_findings, backends, skipped)


def format_result_json(result: LintResult) -> str:
  """Serializes a `LintResult` to the JSON v1 schema string."""
  counts = {'errors': 0, 'warnings': 0, 'info': 0}
  key_map = {'error': 'errors', 'warning': 'warnings', 'info': 'info'}
  for f in result.findings:
    counts[key_map.get(f.severity, 'info')] += 1
  return json.dumps(
      {
          'version': SCHEMA_VERSION, 'profile': result.profile,
          'backends': list(result.backends),
          'skipped_backends': dict(result.skipped_backends),
          'ok': result.ok, 'counts': counts,
          'findings': [dataclasses.asdict(f) for f in result.findings],
      },
      indent=2,
  )


def format_result_text(result: LintResult) -> str:
  """Formats a `LintResult` as human-readable diagnostic lines."""
  lines: list[str] = []
  for f in result.findings:
    lines.append(
        f'{f.file}:{f.line}:{f.col}: '
        f'{f.severity.upper()} [{f.rule}] ({f.backend}) {f.message}'
    )
    if f.fix:
      lines.append(f'  fix: {f.fix}')
  return '\n'.join(lines)


def main(argv: Sequence[str] | None = None) -> int:
  """CLI entry point returning exit code 0 (clean), 1 (issues), or 2 (err)."""
  import argparse  # pylint: disable=g-import-not-at-top

  parser = argparse.ArgumentParser(
      prog='lint_prose',
      description='Composable prose linter (structural/safety + Vale).',
  )
  parser.add_argument(
      '--profile', choices=('human-doc', 'cl-desc', 'bug'), default='human-doc',
      help='Lint profile (default: human-doc).',
  )
  parser.add_argument(
      '--format', choices=('text', 'json'), default='text',
      help='Output format (default: text).',
  )
  parser.add_argument('--strict', action='store_true',
                      help='Exit 1 on warnings as well as errors.')
  parser.add_argument('--safety-only', action='store_true',
                      help='Run non-overridable Python safety rules only.')
  parser.add_argument('--no-vale', action='store_true',
                      help='Run Python structural and safety checks only.')
  parser.add_argument('--overlay', default=None,
                      help='Optional overlay dir (overlay.json + vale_styles).')
  parser.add_argument('files', nargs='*',
                      help='Files to lint, or "-" for stdin (default: stdin).')
  try:
    args = parser.parse_args(argv)
  except SystemExit as err:
    return int(err.code) if isinstance(err.code, int) else 2

  try:
    result = lint_files(
        args.files or ('-',), profile=args.profile, strict=args.strict,
        safety_only=args.safety_only, use_vale=not args.no_vale,
        overlay_dir=args.overlay,
    )
  except (OSError, ValueError) as err:
    sys.stderr.write(f'lint_prose: error: {err}\n')
    return 2

  for backend, reason in result.skipped_backends.items():
    sys.stderr.write(f'lint_prose: skipped {backend} ({reason})\n')
  if args.format == 'json':
    sys.stdout.write(format_result_json(result) + '\n')
  elif rendered := format_result_text(result):
    sys.stdout.write(rendered + '\n')
  return 0 if result.ok else 1


if __name__ == '__main__':
  sys.exit(main())
