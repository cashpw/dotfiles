"""Isolated Harper CLI backend staging, Org projection, and JSON parsing."""

import bisect
from collections.abc import Iterable, Mapping, Sequence
import dataclasses
import json
import os
import re
import subprocess
import tempfile

from . import config as config_loader
from . import mask_blocks
from . import mask_org
from . import models

_HARPER_BIN_ENV_VAR = 'LINT_PROSE_HARPER_BIN'
_RE2_META_RE = re.compile(r'[\\^$.|?*+()\[\]{}]')
_UPPER_ACRONYM_RE = re.compile(r'^[A-Z]{2,}$')
_HARPER_BLANK_ZONES = (
    models.LineZone.FENCE | models.LineZone.QUOTE | models.LineZone.NOEXPORT
)

_ORG_PROSE_KEYWORD_RE = re.compile(
    r'^([ \t]*#\+(?:title|subtitle|description|caption):[ \t]*)(.*)$',
    re.IGNORECASE,
)
_ORG_FN_REF_RE = re.compile(r'\[fn:[A-Za-z0-9_-]*\]')
_ORG_INLINE_SRC_RE = re.compile(r'src_[A-Za-z0-9_+-]+(?:\[[^\]]*\])?\{[^}]*\}')
_BARE_URL_RE = re.compile(r'https?://[^\s<>]+')

_CAMEL_OR_PASCAL_RE = re.compile(r'[a-z][A-Z]')
_ACRONYM_PASCAL_RE = re.compile(r'[A-Z]{3,}[a-z]')
_ASCII_ALNUM_RE = re.compile(r'[A-Za-z0-9]')
_SPACES_RULES: frozenset[str] = frozenset({'Spaces', 'NoFrenchSpaces'})
_BENIGN_STDERR_PREFIXES: tuple[str, ...] = (
    'Note: Using user dictionary at ',
    'Error: Lints were found',
)


@dataclasses.dataclass(frozen=True, slots=True)
class _StagedDoc:
  """Original document paired with its staged Harper input lines."""

  doc: models.MaskedDocument
  prepared_lines: tuple[str, ...]
  prepared_line_starts: tuple[int, ...]


def describe_rejected_harper_override(harper_bin: str | None = None) -> str:
  """Returns a diagnostic when an explicit or env Harper override is unusable.

  Args:
    harper_bin: Explicit Harper binary path override, or None to check
      `LINT_PROSE_HARPER_BIN`.

  Returns:
    Human-readable rejection detail, or empty string when no override was
    rejected.
  """
  return config_loader.describe_rejected_binary_override(
      harper_bin, arg_name='harper_bin', env_var=_HARPER_BIN_ENV_VAR
  )


def resolve_harper_binary(
    harper_bin: str | None = None,
    *,
    fallback_names: Sequence[str] = (),
) -> str | None:
  """Resolves an executable Harper CLI binary from override, env, or search.

  Resolution order:
    1. Explicit `harper_bin` argument (expands `~`; returns None if
       non-executable; no fallback).
    2. `LINT_PROSE_HARPER_BIN` environment variable when non-empty after
       stripping whitespace (expands `~`; returns None if non-executable; no
       fallback).
    3. Each name in `('harper-cli', *fallback_names)` in order, checking
       `shutil.which(name)` and then `~/.local/bin/<name>`.

  Args:
    harper_bin: Explicit path to a Harper CLI binary, or None to check
      environment and search paths.
    fallback_names: Optional ordered executable names searched after
      `'harper-cli'`.

  Returns:
    Path to an executable Harper CLI binary, or None when none is found.
  """
  return config_loader.resolve_backend_binary(
      harper_bin,
      env_var=_HARPER_BIN_ENV_VAR,
      default_name='harper-cli',
      fallback_names=fallback_names,
  )


def build_dictionary_words(
    *sources: Iterable[str],
) -> tuple[str, ...]:
  """Builds a deduplicated, regex-safe Harper word list from raw term sources.

  Drops blank lines, `#` comments, multi-word entries containing whitespace,
  and entries containing Go RE2 regex metacharacters. Emits `<ACRONYM>s`
  alongside pure-uppercase `[A-Z]{2,}` acronyms so plurals pass `SpellCheck`.

  Args:
    *sources: Iterables of raw dictionary, glossary, or vocabulary lines.

  Returns:
    Deduplicated tuple of literal single-word entries preserving case and order.
  """
  seen: dict[str, None] = {}
  for source in sources:
    for raw_entry in source:
      word = raw_entry.strip()
      if not word or word.startswith('#'):
        continue
      if any(ch.isspace() for ch in word) or _RE2_META_RE.search(word):
        continue
      seen[word] = None
      if _UPPER_ACRONYM_RE.match(word):
        seen[f'{word}s'] = None
  return tuple(seen)


def _backtick_mask(length: int) -> str:
  """Returns a same-length Markdown inline code placeholder (or spaces)."""
  if length >= 3:
    return '`' + ' ' * (length - 2) + '`'
  return ' ' * length


def _project_org_inline(line: str) -> str:
  """Projects Org inline syntax into same-length Markdown-safe text."""
  if not (
      '=' in line
      or '~' in line
      or '[[' in line
      or '[cite' in line
      or '[fn:' in line
      or 'src_' in line
  ):
    return line

  chars = list(line)
  pos = 0
  line_len = len(line)
  while pos < line_len:
    char = line[pos]
    if char in ('=', '~'):
      if (
          span_end := mask_org.find_org_code_span_end(line, pos, line_len)
      ) is not None:
        chars[pos:span_end] = list(_backtick_mask(span_end - pos))
        pos = span_end
        continue
    elif line.startswith('[[', pos):
      if (parsed := mask_org.parse_org_link(line, pos)) is not None:
        if parsed.desc_start is None or parsed.desc_end is None:
          chars[pos : parsed.link_end] = list(
              _backtick_mask(parsed.link_end - pos)
          )
        else:
          prefix_len = parsed.desc_start - pos
          chars[pos : parsed.desc_start] = list(
              _backtick_mask(prefix_len - 1) + ' '
          )
          desc_pos = parsed.desc_start
          while desc_pos < parsed.desc_end:
            if (
                line[desc_pos] in ('=', '~')
                and (
                    span_end := mask_org.find_org_code_span_end(
                        line, desc_pos, parsed.desc_end
                    )
                )
                is not None
            ):
              chars[desc_pos:span_end] = list(
                  _backtick_mask(span_end - desc_pos)
              )
              desc_pos = span_end
            else:
              desc_pos += 1
          chars[parsed.desc_end : parsed.link_end] = [' '] * (
              parsed.link_end - parsed.desc_end
          )
        pos = parsed.link_end
        continue
    elif line.startswith('[cite', pos):
      if cite_match := mask_org.ORG_CITE_RE.match(line, pos):
        end = cite_match.end()
        chars[pos:end] = list(_backtick_mask(end - pos))
        pos = end
        continue
    elif line.startswith('[fn:', pos):
      if fn_match := _ORG_FN_REF_RE.match(line, pos):
        end = fn_match.end()
        chars[pos:end] = list(_backtick_mask(end - pos))
        pos = end
        continue
    elif line.startswith('src_', pos) and (
        pos == 0 or not (line[pos - 1].isalnum() or line[pos - 1] == '_')
    ):
      if src_match := _ORG_INLINE_SRC_RE.match(line, pos):
        end = src_match.end()
        chars[pos:end] = list(_backtick_mask(end - pos))
        pos = end
        continue
    pos += 1
  return ''.join(chars)


def _project_org_heading(line: str) -> str:
  """Projects an Org heading into a same-length Markdown ATX heading."""
  match = mask_blocks.ORG_HEADING_RE.match(line)
  if not match:
    return _project_org_inline(line)
  prefix_end = match.start(2)
  rest = line[prefix_end:]
  if todo_match := mask_org.ORG_TODO_PREFIX_RE.match(rest):
    prefix_end += todo_match.end()
    rest = line[prefix_end:]
  if prio_match := mask_org.ORG_PRIORITY_PREFIX_RE.match(rest):
    prefix_end += prio_match.end()
    rest = line[prefix_end:]
  tail_start = len(line)
  if tag_match := mask_org.ORG_HEADING_TAGS_RE.search(rest):
    tail_start = prefix_end + tag_match.start()
  title_text = line[prefix_end:tail_start]
  if not title_text.strip():
    return ''
  return (
      '#'
      + ' ' * (prefix_end - 1)
      + _project_org_inline(title_text)
      + ' ' * (len(line) - tail_start)
  )


def _overlaps_any(
    start: int, end: int, ranges: Sequence[tuple[int, int]]
) -> bool:
  for range_start, range_end in ranges:
    if range_end <= start:
      continue
    if range_start >= end:
      break
    return True
  return False


def _build_org_mask_scan_line(
    projected_line: str,
    backtick_ranges: Sequence[tuple[int, int]],
) -> str:
  """Returns `projected_line` with backtick spans and bare URLs space-masked."""
  chars = list(projected_line)
  for start, end in backtick_ranges:
    chars[start:end] = [' '] * (end - start)
  if 'http://' in projected_line or 'https://' in projected_line:
    temp = ''.join(chars)
    for url_match in _BARE_URL_RE.finditer(temp):
      start, end = url_match.start(), url_match.end()
      chars[start:end] = [' '] * (end - start)
  return ''.join(chars)


def _apply_mask_patterns(
    prepared_line: str,
    scan_line: str,
    mask_patterns: Sequence[re.Pattern[str]],
    *,
    protected: Sequence[tuple[int, int]] | None = None,
) -> str:
  """Masks `mask_patterns` matches outside code/URLs with same-length ticks."""
  if not mask_patterns or not prepared_line:
    return prepared_line
  protected_ranges = (
      tuple(
          (start, end)
          for start, _, _, end in mask_blocks.iter_backtick_spans(prepared_line)
      )
      if protected is None
      else protected
  )
  raw_spans: list[tuple[int, int]] = []
  for pattern in mask_patterns:
    for match in pattern.finditer(scan_line):
      start, end = match.start(), match.end()
      if start < end and not _overlaps_any(start, end, protected_ranges):
        raw_spans.append((start, end))
  if not raw_spans:
    return prepared_line
  raw_spans.sort()
  merged: list[tuple[int, int]] = []
  for start, end in raw_spans:
    if merged and start <= merged[-1][1]:
      merged[-1] = (merged[-1][0], max(merged[-1][1], end))
    else:
      merged.append((start, end))
  chars = list(prepared_line)
  line_len = len(prepared_line)
  for start, end in merged:
    touches_tick = (start > 0 and prepared_line[start - 1] == '`') or (
        end < line_len and prepared_line[end] == '`'
    )
    replacement = (
        ' ' * (end - start) if touches_tick else _backtick_mask(end - start)
    )
    chars[start:end] = list(replacement)
  return ''.join(chars)


def _prepare_markdown_line(
    source_line: str,
    uncommented_line: str,
    prose_line: str,
    mask_patterns: Sequence[re.Pattern[str]],
) -> str:
  """Prepares one non-blanked Markdown, email, or commit line for Harper."""
  if not uncommented_line.strip():
    return ''
  if uncommented_line != source_line and source_line.lstrip().startswith(
      '<!--'
  ):
    lead_spaces = len(uncommented_line) - len(uncommented_line.lstrip(' '))
    if lead_spaces >= 4:
      prepared = (
          _backtick_mask(lead_spaces - 1) + ' ' + uncommented_line[lead_spaces:]
      )
    else:
      prepared = uncommented_line
  else:
    prepared = uncommented_line
  return _apply_mask_patterns(prepared, prose_line, mask_patterns)


def _prepare_org_line(
    source_line: str,
    uncommented_line: str,
    zone: models.LineZone,
    mask_patterns: Sequence[re.Pattern[str]],
) -> str:
  """Projects one Org line into same-length Markdown prose for Harper."""
  if zone & (_HARPER_BLANK_ZONES | models.LineZone.HORIZONTAL_RULE):
    return ''
  if kw_match := _ORG_PROSE_KEYWORD_RE.match(source_line):
    prefix, value = kw_match.group(1), kw_match.group(2)
    if not value.strip():
      return ''
    projected = '#' + ' ' * (len(prefix) - 1) + _project_org_inline(value)
  elif (zone & models.LineZone.FRONTMATTER) or not uncommented_line.strip():
    return ''
  elif (zone & models.LineZone.TABLE) and mask_org.ORG_TABLE_HLINE_RE.match(
      source_line
  ):
    return source_line.replace('+', '|')
  else:
    projected = (
        _project_org_heading(source_line)
        if mask_blocks.ORG_HEADING_RE.match(source_line)
        else _project_org_inline(source_line)
    )
  if not mask_patterns or not projected:
    return projected
  backtick_ranges = tuple(
      (start, end)
      for start, _, _, end in mask_blocks.iter_backtick_spans(projected)
  )
  return _apply_mask_patterns(
      projected,
      _build_org_mask_scan_line(projected, backtick_ranges),
      mask_patterns,
      protected=backtick_ranges,
  )


def prepare_harper_input(
    doc: models.MaskedDocument,
    *,
    cl_footer_spans: models.ClFooterSpans | None = None,
    mask_patterns: Sequence[re.Pattern[str]] = (),
) -> str:
  """Prepares a line-and-column-preserving `.md` view of `doc` for Harper.

  Blanks `FRONTMATTER`, `FENCE`, `QUOTE`, `NOEXPORT`, full-line comments, and
  (when `cl_footer_spans` is set) CL trailers, footers, `DETAILS`, and
  `KEY=value` lines. Projects Org syntax (`#+TITLE:`/`#+CAPTION:`, headings,
  `=verbatim=`/`~code~`, links, citations, footnotes) to same-length Markdown,
  and masks `mask_patterns` outside inline code and URLs with same-length
  backtick spans.

  Args:
    doc: Masked document to prepare.
    cl_footer_spans: Located CL trailer/footer spans, or None when not linting a
      CL description.
    mask_patterns: Optional precompiled regexes to mask with same-length inline
      code placeholders.

  Returns:
    Prepared Markdown text with identical line count and per-line columns.
  """
  excluded = (
      cl_footer_spans.ignored_indices | cl_footer_spans.footer_indices
      if cl_footer_spans is not None
      else frozenset()
  )
  is_org = doc.syntax == 'org'
  prepared_lines: list[str] = []
  for line_index, source_line in enumerate(doc.source_lines):
    zone = doc.zones[line_index]
    is_cl_blank = line_index in excluded or (
        cl_footer_spans is not None
        and (
            bool(zone & models.LineZone.DETAILS)
            or bool(mask_blocks.FOOTER_TAG_RE.match(source_line.strip()))
        )
    )
    if is_cl_blank:
      prepared_lines.append('')
      continue
    if is_org:
      prepared_lines.append(
          _prepare_org_line(
              source_line,
              doc.uncommented_lines[line_index],
              zone,
              mask_patterns,
          )
      )
      continue
    if zone & (models.LineZone.FRONTMATTER | _HARPER_BLANK_ZONES):
      prepared_lines.append('')
      continue
    prepared_lines.append(
        _prepare_markdown_line(
            source_line,
            doc.uncommented_lines[line_index],
            doc.prose_lines[line_index],
            mask_patterns,
        )
    )
  return '\n'.join(prepared_lines)


def _resolve_lint_span(
    staged: _StagedDoc,
    line: int,
    col: int,
    matched_text: str,
    raw_span: object,
) -> tuple[int, int, int, int]:
  """Resolves 0-based `(start_line, start_col, end_line, end_col)` in staged."""
  line_count = len(staged.prepared_lines)
  if line_count == 0:
    return (0, 0, 0, 0)
  start_line = max(0, min(line - 1, line_count - 1))
  start_col = max(0, col - 1)
  if isinstance(raw_span, Mapping):
    char_start = raw_span.get('char_start')
    char_end = raw_span.get('char_end')
    if (
        isinstance(char_start, int)
        and not isinstance(char_start, bool)
        and isinstance(char_end, int)
        and not isinstance(char_end, bool)
        and 0 <= char_start <= char_end
    ):
      if char_end > char_start:
        end_slot = (
            bisect.bisect_right(staged.prepared_line_starts, char_end - 1) - 1
        )
        end_line = max(start_line, min(end_slot, line_count - 1))
        end_col = max(0, char_end - staged.prepared_line_starts[end_line])
      else:
        end_line = start_line
        end_col = start_col
      return (start_line, start_col, end_line, end_col)
  if '\n' in matched_text:
    parts = matched_text.split('\n')
    end_line = min(start_line + len(parts) - 1, line_count - 1)
    end_col = len(parts[-1])
  else:
    end_line = start_line
    end_col = start_col + len(matched_text)
  return (start_line, start_col, end_line, end_col)


def _is_code_identifier(
    word: str, source_line: str, start_col: int, end_col: int
) -> bool:
  """Returns True when `word` at `start_col..end_col` is a code identifier."""
  if (
      _CAMEL_OR_PASCAL_RE.search(word)
      or _ACRONYM_PASCAL_RE.search(word)
      or '_' in word
  ):
    return True
  line_len = len(source_line)
  if (
      start_col >= 2
      and start_col <= line_len
      and source_line[start_col - 1] == '_'
      and _ASCII_ALNUM_RE.match(source_line[start_col - 2])
  ):
    return True
  if (
      end_col + 1 < line_len
      and source_line[end_col] == '_'
      and _ASCII_ALNUM_RE.match(source_line[end_col + 1])
  ):
    return True
  return False


def _should_suppress_harper_lint(
    staged: _StagedDoc,
    rule_name: str,
    line: int,
    col: int,
    matched_text: str,
    raw_span: object,
) -> bool:
  """Applies Emacs-parity and projection post-filters to one Harper lint."""
  if not staged.doc.source_lines:
    return False
  start_line, start_col, end_line, end_col = _resolve_lint_span(
      staged, line, col, matched_text, raw_span
  )
  if rule_name in _SPACES_RULES:
    if start_line == end_line:
      source_line = staged.doc.source_lines[start_line]
      prepared_line = staged.prepared_lines[start_line]
      if source_line[start_col:end_col] != prepared_line[start_col:end_col]:
        return True
      if (
          end_col > start_col
          and end_col <= len(source_line)
          and not source_line[:end_col].strip(' \t')
      ):
        return True
    else:
      for idx in range(start_line, end_line + 1):
        if staged.doc.source_lines[idx] != staged.prepared_lines[idx]:
          return True
    return False

  if rule_name == 'SpellCheck':
    if start_line == end_line:
      source_line = staged.doc.source_lines[start_line]
      word = (
          source_line[start_col:end_col]
          if start_col < end_col <= len(source_line)
          else matched_text
      )
      return _is_code_identifier(word, source_line, start_col, end_col)
    return bool(
        _CAMEL_OR_PASCAL_RE.search(matched_text)
        or _ACRONYM_PASCAL_RE.search(matched_text)
        or '_' in matched_text
    )

  if rule_name == 'LongSentences':
    list_re = (
        mask_blocks.ORG_LIST_ANY_ITEM_RE
        if staged.doc.syntax == 'org'
        else mask_blocks.LIST_ANY_ITEM_RE
    )
    for idx in range(start_line, end_line + 1):
      if (staged.doc.zones[idx] & models.LineZone.TABLE) or list_re.match(
          staged.doc.source_lines[idx]
      ):
        return True
  return False


def _coerce_pos_int(raw: object, default: int = 1) -> int:
  if isinstance(raw, int) and not isinstance(raw, bool):
    return max(1, raw)
  return default


def _parse_harper_json_for_staged(
    raw_stdout: str,
    staged_by_basename: Mapping[str, _StagedDoc],
) -> tuple[models.Finding, ...] | None:
  """Parses `harper-cli lint --format json` stdout, or None on invalid JSON."""
  text = raw_stdout.strip()
  if not text:
    return ()
  try:
    payload = json.loads(text)
  except json.JSONDecodeError:
    return None
  if not isinstance(payload, list):
    return None

  findings: list[models.Finding] = []
  for entry in payload:
    if not isinstance(entry, dict):
      return None
    raw_file = entry.get('file')
    lints = entry.get('lints')
    if not isinstance(raw_file, str) or not isinstance(lints, list):
      return None
    staged = staged_by_basename.get(os.path.basename(raw_file))
    if staged is None:
      continue
    for lint in lints:
      if not isinstance(lint, dict):
        continue
      rule_name = str(lint.get('rule', '')).strip() or 'unknown'
      line = _coerce_pos_int(lint.get('line'), 1)
      col = _coerce_pos_int(lint.get('column'), 1)
      matched_text = str(lint.get('matched_text', ''))
      message = str(lint.get('message', ''))
      suggestions = lint.get('suggestions')
      fix = (
          str(suggestions[0])
          if isinstance(suggestions, list) and suggestions
          else ''
      )
      if _should_suppress_harper_lint(
          staged, rule_name, line, col, matched_text, lint.get('span')
      ):
        continue
      findings.append(
          models.Finding(
              file=staged.doc.filename,
              line=line,
              col=col,
              rule=f'harper.{rule_name}',
              severity='warning',
              backend='harper',
              match=matched_text,
              message=message,
              fix=fix,
          )
      )
  findings.sort(
      key=lambda finding: (
          finding.file,
          finding.line,
          finding.col,
          finding.rule,
          finding.message,
      )
  )
  return tuple(findings)


def parse_harper_json(
    raw_stdout: str,
    docs_by_basename: Mapping[str, models.MaskedDocument],
    *,
    prepared_lines_by_basename: Mapping[str, Sequence[str]] | None = None,
) -> tuple[models.Finding, ...] | None:
  """Parses `harper-cli lint --format json` stdout into normalized findings.

  Args:
    raw_stdout: Standard output produced by `harper-cli lint --format json`.
    docs_by_basename: Map from staged file basename (e.g. `'0000.md'`) to its
      original `MaskedDocument`.
    prepared_lines_by_basename: Optional map from staged basename to prepared
      lines (defaults to `doc.source_lines` when omitted).

  Returns:
    Deterministically sorted tuple of `Finding` objects, or None when
    `raw_stdout` is not a valid Harper JSON list.
  """
  staged_by_basename: dict[str, _StagedDoc] = {}
  for basename, doc in docs_by_basename.items():
    lines = (
        tuple(prepared_lines_by_basename[basename])
        if prepared_lines_by_basename is not None
        and basename in prepared_lines_by_basename
        else doc.source_lines
    )
    staged_by_basename[basename] = _StagedDoc(
        doc=doc,
        prepared_lines=lines,
        prepared_line_starts=mask_blocks.compute_line_starts(lines),
    )
  return _parse_harper_json_for_staged(raw_stdout, staged_by_basename)


def _clean_harper_stderr(raw_stderr: str) -> str:
  """Filters benign Harper dictionary and lint-found status lines."""
  kept: list[str] = []
  for raw_line in raw_stderr.splitlines():
    stripped = raw_line.strip()
    if not stripped:
      continue
    if stripped.startswith(_BENIGN_STDERR_PREFIXES):
      continue
    kept.append(stripped)
  return ' '.join(kept)


def _normalize_ignore_rules(disabled_rules: Sequence[str]) -> tuple[str, ...]:
  """Strips optional `harper.` prefixes and deduplicates `--ignore` rules."""
  seen_lower: dict[str, str] = {}
  for raw_rule in disabled_rules:
    rule = raw_rule.strip()
    if rule.lower().startswith('harper.'):
      rule = rule[len('harper.') :].strip()
    if not rule or rule.startswith('-') or ',' in rule:
      continue
    lower = rule.lower()
    if lower not in seen_lower:
      seen_lower[lower] = rule
  return tuple(seen_lower.values())


def run_harper_batch(
    prepared_docs: Sequence[
        tuple[models.MaskedDocument, models.ClFooterSpans | None]
    ],
    *,
    dialect: str = 'American',
    disabled_rules: Sequence[str] = (),
    overlay_dir: str | None = None,
    glossary_terms: Sequence[str] = (),
    known_acronyms: Iterable[str] = (),
    use_user_glossary: bool = True,
    user_dict_path: str | None = None,
    mask_patterns: Sequence[re.Pattern[str]] = (),
    harper_bin: str | None = None,
    fallback_bin_names: Sequence[str] = (),
    timeout_s: float = models.DEFAULT_HARPER_TIMEOUT_S,
) -> models.HarperRunOutcome:
  """Stages all batch documents and runs `harper-cli lint` once.

  Args:
    prepared_docs: Sequence of `(doc, cl_footer_spans)` tuples to lint in one
      batched `harper-cli` invocation.
    dialect: English dialect passed via `--dialect`.
    disabled_rules: Harper rule names (bare or `harper.`-prefixed) passed via
      `--ignore`.
    overlay_dir: Optional resolved overlay directory for reading `accept.txt`
      vocabulary terms.
    glossary_terms: Pre-loaded user and CLI glossary terms.
    known_acronyms: Known acronyms accepted without `SpellCheck` warnings.
    use_user_glossary: When True, merges `~/.config/harper-ls/dictionary.txt`
      (or `user_dict_path`) into the ephemeral user dictionary.
    user_dict_path: Optional explicit Harper user dictionary path (used when
      `use_user_glossary=True`), or None to check
      `~/.config/harper-ls/dictionary.txt`.
    mask_patterns: Optional precompiled regexes masked to same-length inline
      code spans before linting.
    harper_bin: Explicit Harper CLI binary path, or None to auto-discover.
    fallback_bin_names: Optional ordered executable names searched after
      `'harper-cli'` when overrides are unset.
    timeout_s: Subprocess timeout in seconds for the batch invocation.

  Returns:
    `HarperRunOutcome` containing normalized findings or skip diagnostics.
  """
  resolved_bin = resolve_harper_binary(
      harper_bin, fallback_names=fallback_bin_names
  )
  if resolved_bin is None:
    return models.HarperRunOutcome(
        skip_reason='binary_not_found',
        detail=describe_rejected_harper_override(harper_bin),
    )
  if not prepared_docs:
    return models.HarperRunOutcome()

  user_dict_lines: tuple[str, ...] = ()
  if use_user_glossary:
    resolved_user_dict = os.path.expanduser(
        user_dict_path
        if user_dict_path is not None
        else os.path.join('~', '.config', 'harper-ls', 'dictionary.txt')
    )
    if os.path.isfile(resolved_user_dict):
      with open(resolved_user_dict, encoding='utf-8') as dict_file:
        user_dict_lines = tuple(dict_file.read().splitlines())

  overlay_vocab_terms = config_loader.load_overlay_vocab_terms(overlay_dir)
  dict_words = build_dictionary_words(
      user_dict_lines,
      glossary_terms,
      overlay_vocab_terms,
      known_acronyms,
  )

  with tempfile.TemporaryDirectory(prefix='lint_prose_harper_') as tmp_dir:
    file_dict_dir = os.path.join(tmp_dir, 'file_dicts')
    os.makedirs(file_dict_dir)
    staged_dict_path = os.path.join(tmp_dir, 'dictionary.txt')
    with open(staged_dict_path, 'w', encoding='utf-8') as dict_file:
      if dict_words:
        dict_file.write('\n'.join(dict_words) + '\n')

    staged_paths: list[str] = []
    staged_by_basename: dict[str, _StagedDoc] = {}
    for index, (doc, cl_spans) in enumerate(prepared_docs):
      basename = f'{index:04d}.md'
      staged_path = os.path.join(tmp_dir, basename)
      prepared_text = prepare_harper_input(
          doc, cl_footer_spans=cl_spans, mask_patterns=mask_patterns
      )
      prepared_lines = (
          tuple(prepared_text.split('\n'))
          if prepared_text or doc.source_lines
          else ()
      )
      with open(staged_path, 'w', encoding='utf-8') as staged_file:
        staged_file.write(prepared_text)
      staged_paths.append(staged_path)
      staged_by_basename[basename] = _StagedDoc(
          doc=doc,
          prepared_lines=prepared_lines,
          prepared_line_starts=mask_blocks.compute_line_starts(prepared_lines),
      )

    cmd = [
        resolved_bin,
        'lint',
        '--format',
        'json',
        '--quiet',
        '--no-parallel',
        '--dialect',
        dialect,
        '--user-dict-path',
        staged_dict_path,
        '--file-dict-path',
        file_dict_dir,
    ]
    if ignore_rules := _normalize_ignore_rules(disabled_rules):
      cmd.extend(['--ignore', ','.join(ignore_rules)])
    cmd.extend(staged_paths)

    try:
      proc = subprocess.run(
          cmd,
          text=True,
          capture_output=True,
          timeout=timeout_s,
          check=False,
      )
    except subprocess.TimeoutExpired as err:
      return models.HarperRunOutcome(skip_reason='timeout', detail=str(err))
    except OSError as err:
      return models.HarperRunOutcome(
          skip_reason='execution_error', detail=str(err)
      )

  raw_stderr = proc.stderr or ''
  cleaned_stderr = _clean_harper_stderr(raw_stderr)
  if proc.returncode not in (0, 1):
    return models.HarperRunOutcome(
        skip_reason='execution_error',
        detail=(
            cleaned_stderr
            or raw_stderr.strip()
            or f'exit code {proc.returncode}'
        ),
    )

  stdout_text = proc.stdout or ''
  if proc.returncode == 1 and not stdout_text.strip():
    return models.HarperRunOutcome(
        skip_reason='execution_error',
        detail=cleaned_stderr or raw_stderr.strip() or 'exit code 1',
    )

  parsed = _parse_harper_json_for_staged(stdout_text, staged_by_basename)
  if parsed is None:
    if proc.returncode == 1:
      return models.HarperRunOutcome(
          skip_reason='execution_error',
          detail=(
              cleaned_stderr
              or raw_stderr.strip()
              or stdout_text.strip()
              or 'exit code 1'
          ),
      )
    return models.HarperRunOutcome(
        skip_reason='invalid_json',
        detail=cleaned_stderr or 'invalid JSON output from harper-cli',
    )
  return models.HarperRunOutcome(findings=parsed, detail=cleaned_stderr)
