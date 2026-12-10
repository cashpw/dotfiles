"""Unexpanded-acronym and reverse-definition (`ACR (Full Name)`) checks."""

from collections.abc import Sequence, Set
import re

from . import models

_ACRONYM_SKIP_BASE = models.NON_PROSE | models.LineZone.FOR_AGENTS
_EDITORIAL_TAG_PREFIX_RE = re.compile(r'\[[A-Z][A-Z _-]{2,}:')
_ACRONYM_TOKEN_RE = re.compile(
    r'(?<![A-Za-z0-9_])([A-Z]{3,})(s)?(?![A-Za-z0-9_]|\.[a-z][a-z0-9]{1,5}\b)'
)
# Word body excludes `-` so separating hyphenated segments with `-(?!-)` cannot
# backtrack exponentially on long hyphenated strings without a trailing `(ACR)`.
_FORWARD_DEF_RE = re.compile(
    r'(?P<phrase>\b[A-Za-z][A-Za-z0-9/\']*'
    r'(?:(?:[ \t]+|-(?!-)|[ \t]*\n[ \t]*)[A-Za-z][A-Za-z0-9/\']*){1,7})'
    r'(?:[ \t]+|[ \t]*\n[ \t]*)\(\s*(?P<acr>[A-Z]{3,})(?P<plural>s)?\s*\)'
)
_REVERSE_DEF_RE = re.compile(
    r'(?<![A-Za-z0-9_])(?P<acr>[A-Z]{3,})(?P<plural>s)?'
    r'[ \t]*(?:\n[ \t]*)?'
    r'\([ \t]*(?P<phrase>[A-Za-z](?:[^()\n]|\n(?![ \t]*\n)){2,100}?)[ \t]*\)'
)
_ALPHA_WORD_RE = re.compile(r'[A-Za-z]+')

_NON_EXPANSION_LEAD_WORDS: frozenset[str] = frozenset({
    'a',
    'also',
    'an',
    'and',
    'as',
    'at',
    'both',
    'by',
    'default',
    'e',
    'eg',
    'enabled',
    'disabled',
    'for',
    'formerly',
    'from',
    'i',
    'ie',
    'if',
    'in',
    'not',
    'note',
    'now',
    'of',
    'on',
    'only',
    'optional',
    'or',
    'previously',
    'required',
    'see',
    'such',
    'the',
    'to',
    'unless',
    'used',
    'via',
    'when',
    'where',
    'with',
    'without',
})
_FUNCTION_WORDS: frozenset[str] = frozenset({
    'a',
    'an',
    'and',
    'at',
    'by',
    'for',
    'from',
    'in',
    'of',
    'on',
    'or',
    'the',
    'to',
    'with',
})


def _is_subsequence(needle: str, haystack: str) -> bool:
  """Returns True when every character in `needle` appears in `haystack`."""
  cursor = 0
  for char in needle:
    found = haystack.find(char, cursor)
    if found == -1:
      return False
    cursor = found + 1
  return True


def _word_matches_letter(upper_word: str, char: str) -> bool:
  """Returns True when `upper_word` starts with `char` or `X` alias prefixes."""
  return upper_word.startswith(char) or (
      char == 'X' and upper_word.startswith(('CROSS', 'EX', 'TRANS'))
  )


def _letters_match_phrase(acronym: str, words: Sequence[str]) -> bool:
  """Checks whether `acronym` letters map onto word starts in `words`."""
  upper_words = tuple(word.upper() for word in words)
  if not _word_matches_letter(upper_words[0], acronym[0]):
    return False
  all_initials = ''.join(word[0] for word in upper_words)
  if _is_subsequence(acronym, all_initials):
    return True
  # Support compound initials (HyperText -> HT, Cross-Site -> XS, Trans -> X)
  # while allowing at most one internal letter per matched word.

  failed: set[tuple[int, int, bool, bool]] = set()
  acr_len = len(acronym)
  word_count = len(upper_words)

  def _match(
      acr_idx: int,
      word_idx: int,
      used_internal: bool,
      multi_word: bool,
  ) -> bool:
    if acr_idx == acr_len:
      return multi_word
    state = (acr_idx, word_idx, used_internal, multi_word)
    if state in failed:
      return False
    char = acronym[acr_idx]
    for next_idx in range(word_idx + 1, word_count):
      if _word_matches_letter(upper_words[next_idx], char):
        if _match(acr_idx + 1, next_idx, False, True):
          return True
    if not used_internal and char in upper_words[word_idx][1:]:
      if _match(acr_idx + 1, word_idx, True, multi_word):
        return True
    failed.add(state)
    return False

  return _match(1, 0, False, False)


def is_acronym_expansion(acronym: str, phrase: str) -> bool:
  """Returns True when `phrase` looks like an expansion of `acronym`."""
  if any(ch.isdigit() for ch in phrase):
    return False
  words = _ALPHA_WORD_RE.findall(phrase)
  if len(words) < 2 or len(words) > max(8, len(acronym) + 4):
    return False
  if words[0].lower() in _NON_EXPANSION_LEAD_WORDS:
    return False
  content_words = [
      word for word in words if word.lower() not in _FUNCTION_WORDS
  ]
  if len(content_words) < 2:
    return False
  return _letters_match_phrase(acronym, words)


def _is_forward_expansion_phrase(acronym: str, phrase: str) -> bool:
  """Returns True when a trailing suffix of `phrase` expands `acronym`."""
  words = _ALPHA_WORD_RE.findall(phrase)
  if len(words) < 2:
    return False
  for start in range(len(words) - 1):
    if is_acronym_expansion(acronym, ' '.join(words[start:])):
      return True
  return False


def _blank_editorial_tag_prefixes(text: str) -> str:
  """Blanks uppercase bracket tags like `[NEEDS HUMAN INPUT:` preserving len."""
  if '[' not in text:
    return text
  return _EDITORIAL_TAG_PREFIX_RE.sub(lambda m: ' ' * len(m.group(0)), text)


def _build_acronym_scan_text(
    doc: models.MaskedDocument, *, skip_details: bool
) -> str:
  """Returns line-aligned masked prose text with skipped zones blanked."""
  skip_mask = (
      _ACRONYM_SKIP_BASE | models.LineZone.DETAILS
      if skip_details
      else _ACRONYM_SKIP_BASE
  )
  return '\n'.join(
      ' ' * len(line)
      if (zone & skip_mask)
      else _blank_editorial_tag_prefixes(line)
      for line, zone in zip(doc.prose_lines, doc.zones, strict=True)
  )


def _collect_forward_defs(scan_text: str) -> dict[str, int]:
  """Maps each acronym to the earliest character offset of `Full Name (ACR)`."""
  forward_defs: dict[str, int] = {}
  for match in _FORWARD_DEF_RE.finditer(scan_text):
    acr = match.group('acr')
    if not _is_forward_expansion_phrase(acr, match.group('phrase')):
      continue
    acr_start = match.start('acr')
    if acr not in forward_defs or acr_start < forward_defs[acr]:
      forward_defs[acr] = acr_start
  return forward_defs


def _collect_reverse_defs(
    doc: models.MaskedDocument, scan_text: str
) -> tuple[dict[str, int], list[models.Finding]]:
  """Collects reverse `ACR (Full Name)` offsets and rewrite findings."""
  reverse_defs: dict[str, int] = {}
  findings: list[models.Finding] = []
  for match in _REVERSE_DEF_RE.finditer(scan_text):
    acr = match.group('acr')
    plural = match.group('plural') or ''
    phrase = ' '.join(match.group('phrase').split())
    if not is_acronym_expansion(acr, phrase):
      continue
    start = match.start()
    if acr not in reverse_defs or start < reverse_defs[acr]:
      reverse_defs[acr] = start
    line_number, column = doc.offset_to_line_col(start)
    acr_token = f'{acr}{plural}'
    rewritten = f'{phrase} ({acr_token})'
    matched_text = ' '.join(match.group(0).split())[:60]
    findings.append(
        models.Finding(
            file=doc.filename,
            line=line_number,
            col=column,
            rule='unexpanded-acronym',
            severity='warning',
            backend='structural',
            match=matched_text,
            message=(
                f'Acronym "{acr_token}" is expanded in reverse order; '
                f'please rewrite to "{rewritten}".'
            ),
            fix=f'Please rewrite to "{rewritten}".',
        )
    )
  return (reverse_defs, findings)


def _collect_unexpanded_findings(
    doc: models.MaskedDocument,
    scan_text: str,
    *,
    allowed: Set[str],
    min_count: int,
    forward_defs: dict[str, int],
    reverse_defs: dict[str, int],
) -> list[models.Finding]:
  """Flags unknown acronyms used without an earlier expansion or reverse def."""
  occurrences: dict[str, list[tuple[int, str]]] = {}
  for match in _ACRONYM_TOKEN_RE.finditer(scan_text):
    acr = match.group(1)
    if acr in allowed:
      continue
    occurrences.setdefault(acr, []).append((match.start(1), match.group(0)))

  findings: list[models.Finding] = []
  for acr, occs in occurrences.items():
    if len(occs) < min_count:
      continue
    intro_offsets = [
        offset
        for offset in (forward_defs.get(acr), reverse_defs.get(acr))
        if offset is not None
    ]
    first_intro = min(intro_offsets) if intro_offsets else None
    first_offset, first_token = occs[0]
    if first_intro is not None and first_offset >= first_intro:
      continue

    line_number, column = doc.offset_to_line_col(first_offset)
    if (fwd_offset := forward_defs.get(acr)) is not None:
      def_line, _ = doc.offset_to_line_col(fwd_offset)
      message = (
          f'Acronym "{first_token}" is used before its first expansion on line'
          f' {def_line}; define as "Full Name ({first_token})" on first use.'
      )
    elif len(occs) > 1:
      message = (
          f'Unexpanded acronym "{first_token}" (used {len(occs)} times '
          'without an earlier expansion); define as '
          f'"Full Name ({first_token})" on first use.'
      )
    else:
      message = (
          f'Unexpanded acronym "{first_token}"; define as '
          f'"Full Name ({first_token})" on first use.'
      )
    findings.append(
        models.Finding(
            file=doc.filename,
            line=line_number,
            col=column,
            rule='unexpanded-acronym',
            severity='warning',
            backend='structural',
            match=first_token,
            message=message,
            fix=f'Spell out as "Full Name ({first_token})" on first use.',
        )
    )
  return findings


def check_unexpanded_acronyms(
    doc: models.MaskedDocument,
    cfg: models.AcronymsConfig,
    *,
    known_acronyms: Set[str],
) -> tuple[models.Finding, ...]:
  """Flags unexpanded acronyms and reverse-order `ACR (Full Name)` definitions.

  Checks masked prose (skipping code spans, fences, URLs, frontmatter,
  `For agents`, bracketed editorial tag prefixes, and `<details>` when
  `cfg.skip_details` is enabled). Flags reverse definitions of the form
  `ACR (Full Name)` with rewrite guidance (`Full Name (ACR)`), and flags any
  unknown acronym occurring at least `cfg.min_count` times without an earlier
  expansion or reverse definition.

  Args:
    doc: Masked document to scan.
    cfg: Per-profile acronym settings (`enabled`, `min_count`, `skip_details`).
    known_acronyms: Pre-normalized base, overlay, and glossary known acronyms.

  Returns:
    Tuple of `'unexpanded-acronym'` findings in document order.
  """
  if not cfg.enabled or not doc.prose_lines:
    return ()

  scan_text = _build_acronym_scan_text(doc, skip_details=cfg.skip_details)
  if not scan_text.strip():
    return ()

  forward_defs = _collect_forward_defs(scan_text)
  reverse_defs, findings = _collect_reverse_defs(doc, scan_text)
  findings.extend(
      _collect_unexpanded_findings(
          doc,
          scan_text,
          allowed=known_acronyms,
          min_count=max(1, cfg.min_count),
          forward_defs=forward_defs,
          reverse_defs=reverse_defs,
      )
  )
  findings.sort(key=lambda finding: (finding.line, finding.col, finding.match))
  return tuple(findings)
