"""Pure CL description hygiene and required footer checks."""

from collections.abc import Sequence, Set

from . import mask_blocks
from . import models


def _cl_finding(
    doc: models.MaskedDocument,
    line: int,
    col: int,
    match: str,
    message: str,
    fix: str,
    *,
    rule: str = 'cl-hygiene',
    severity: models.Severity = 'error',
    non_overridable: bool = False,
    syntax_error: bool = False,
) -> models.Finding:
  """Builds a structural CL description `Finding` with shared defaults."""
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
      non_overridable=non_overridable,
      syntax_error=syntax_error,
  )


def _last_nonblank_line_number(
    source_lines: Sequence[str],
    ignored_indices: Set[int] = frozenset(),
) -> int:
  """Returns the 1-based line number of the last non-blank, non-ignored line."""
  line_number = len(source_lines)
  while line_number > 0 and (
      (line_number - 1) in ignored_indices
      or not source_lines[line_number - 1].strip()
  ):
    line_number -= 1
  if line_number > 0:
    return line_number
  fallback = len(source_lines)
  while fallback > 1 and not source_lines[fallback - 1].strip():
    fallback -= 1
  return max(1, fallback)


def _find_subject_line(
    doc: models.MaskedDocument,
    ignored_indices: Set[int],
) -> tuple[int, str] | None:
  """Returns `(line_number, rstripped_text)` for the commit subject, or None."""
  is_commit = doc.syntax == 'commit'
  for line_index, line in enumerate(doc.source_lines):
    if line_index in ignored_indices or (
        doc.zones[line_index] & models.CODE_OR_FRONTMATTER
    ):
      continue
    if is_commit:
      if mask_blocks.COMMIT_SCISSOR_RE.match(line):
        return None
      if mask_blocks.COMMIT_JJ_COMMENT_RE.match(
          line
      ) or mask_blocks.COMMIT_HASH_COMMENT_RE.match(line):
        continue
    subject = line.rstrip()
    if subject:
      return (line_index + 1, subject)
  return None


def check_cl_subject(
    doc: models.MaskedDocument,
    max_subject_len: int,
    footer_spans: models.ClFooterSpans | None = None,
) -> tuple[models.Finding, ...]:
  """Checks the first non-ignored subject line for backticks, period, length.

  Args:
    doc: Masked CL description document.
    max_subject_len: Maximum allowed subject line length in characters.
    footer_spans: Optional precomputed CL trailer/footer spans, or None to apply
      no extra ignored indices beyond `CODE_OR_FRONTMATTER` lines (and commit
      comment/scissor lines when `doc.syntax == 'commit'`), unlike
      `check_cl_hygiene`, which computes spans when None.

  Returns:
    Tuple of `'cl-hygiene'` findings for the located subject line, or an empty
    tuple when no non-ignored subject line exists.
  """
  if not doc.source_lines:
    return ()
  ignored = (
      footer_spans.ignored_indices if footer_spans is not None else frozenset()
  )
  located = _find_subject_line(doc, ignored)
  if located is None:
    return ()
  line_number, subject = located

  findings: list[models.Finding] = []
  if (backtick_pos := subject.find('`')) != -1:
    findings.append(
        _cl_finding(
            doc,
            line_number,
            backtick_pos + 1,
            '`',
            'Subject line must be plain text without backticks.',
            f'Remove backticks from line {line_number}.',
        )
    )
  if subject.endswith('.'):
    findings.append(
        _cl_finding(
            doc,
            line_number,
            len(subject),
            '.',
            'Subject line must not end with a trailing period.',
            f'Drop the trailing period on line {line_number}.',
        )
    )
  if len(subject) > max_subject_len:
    findings.append(
        _cl_finding(
            doc,
            line_number,
            max_subject_len + 1,
            subject[max_subject_len:],
            f'Subject line is {len(subject)} characters '
            f'(max {max_subject_len}).',
            f'Shorten line {line_number} to <= {max_subject_len} characters.',
            severity='warning',
        )
    )
  return tuple(findings)


def check_cl_body_structure(
    doc: models.MaskedDocument,
    footer_spans: models.ClFooterSpans,
    banned_headers: Set[str],
) -> tuple[models.Finding, ...]:
  """Checks CL description body for banned headers and nested bullets."""
  excluded = footer_spans.ignored_indices | footer_spans.footer_indices
  skip_zones = models.CODE_OR_FRONTMATTER | models.LineZone.DETAILS
  findings: list[models.Finding] = []
  base_indent: int | None = None

  for line_index, line in enumerate(doc.uncommented_lines):
    stripped = line.strip()
    if (
        (doc.zones[line_index] & skip_zones)
        or line_index in excluded
        or not stripped
    ):
      base_indent = None
      continue

    atx_match = mask_blocks.ATX_HEADING_RE.match(line)
    candidate = atx_match.group(2).strip() if atx_match else stripped
    if (
        len(candidate) > 4
        and candidate.startswith('**')
        and candidate.endswith('**')
    ):
      candidate = candidate[2:-2].strip()
    if candidate.lower() in banned_headers:
      findings.append(
          _cl_finding(
              doc,
              line_index + 1,
              1,
              stripped,
              f'Avoid boilerplate CL section header "{stripped}".',
              'State the motivation and behavior directly in prose.',
          )
      )

    if item_match := mask_blocks.LIST_ANY_ITEM_RE.match(line):
      indent = len(item_match.group(1).replace('\t', '  '))
      is_nested = indent >= 2 or (
          base_indent is not None and indent > base_indent
      )
      if base_indent is None and not is_nested:
        base_indent = indent
      if is_nested:
        findings.append(
            _cl_finding(
                doc,
                line_index + 1,
                1,
                stripped[:40],
                'Nested bullets are disallowed in CL descriptions.',
                'Flatten to a single bullet level or separate paragraphs.',
            )
        )
    elif not line.startswith((' ', '\t')):
      base_indent = None

  return tuple(findings)


def check_cl_markdown_tag(
    doc: models.MaskedDocument,
    footer_spans: models.ClFooterSpans,
    require_markdown_tag: str,
) -> tuple[models.Finding, ...]:
  """Requires `MARKDOWN=true` in the footer when Markdown syntax appears."""
  if not require_markdown_tag:
    return ()
  excluded = footer_spans.ignored_indices | footer_spans.footer_indices
  markdown_zones = (
      models.LineZone.FENCE | models.LineZone.TABLE | models.LineZone.DETAILS
  )
  markdown_lines = [
      *(
          line_index + 1
          for line_index, zone in enumerate(doc.zones)
          if line_index not in excluded and (zone & markdown_zones)
      ),
      *(span.line for span in doc.code_spans if span.line - 1 not in excluded),
      *(
          dest.line
          for dest in doc.link_dests
          if dest.is_markdown_link and dest.line - 1 not in excluded
      ),
  ]
  if not markdown_lines or require_markdown_tag in footer_spans.footer_values:
    return ()
  return (
      _cl_finding(
          doc,
          min(markdown_lines),
          1,
          require_markdown_tag,
          f'Markdown formatting requires "{require_markdown_tag}" '
          'in the footer block.',
          f'Add "{require_markdown_tag}" to the CL description footer.',
          syntax_error=True,
      ),
  )


def check_cl_required_footers(
    doc: models.MaskedDocument,
    footer_spans: models.ClFooterSpans,
    required_tags: Sequence[str],
) -> tuple[models.Finding, ...]:
  """Flags required footer tags absent from the bottom footer block."""
  if not required_tags or not doc.source_lines:
    return ()
  last_line_number = _last_nonblank_line_number(
      doc.source_lines, footer_spans.ignored_indices
  )
  return tuple(
      _cl_finding(
          doc,
          last_line_number,
          1,
          tag,
          f'Missing required final footer tag "{tag}" at bottom of CL '
          'description.',
          f'Place "{tag}" in the final footer tag block.',
          rule='cl-required-footer',
          non_overridable=True,
      )
      for tag in required_tags
      if tag not in footer_spans.footer_values
  )


def check_cl_hygiene(
    doc: models.MaskedDocument,
    cfg: models.ClHygieneConfig,
    footer_spans: models.ClFooterSpans | None = None,
    *,
    require_footers: bool = True,
) -> tuple[models.Finding, ...]:
  """Runs all CL description hygiene checks (subject, body, tag, footers).

  Args:
    doc: Masked CL description document.
    cfg: Compiled CL hygiene configuration for the active profile.
    footer_spans: Precomputed trailer/footer spans, or None to compute them via
      `mask_blocks.locate_cl_trailers_and_footers` using
      `cfg.footer_ignore_prefixes`.
    require_footers: When False, skips required final footer tag checks.

  Returns:
    Tuple of structural findings from subject, body, Markdown tag, and optional
    required footer checks.
  """
  if not doc.source_lines:
    return ()
  if footer_spans is None:
    spans = mask_blocks.locate_cl_trailers_and_footers(
        doc.source_lines,
        cfg.footer_ignore_prefixes,
        zones=doc.zones,
        syntax=doc.syntax,
    )
  else:
    spans = footer_spans
  findings = (
      check_cl_subject(doc, cfg.max_subject_len, footer_spans=spans)
      + check_cl_body_structure(doc, spans, cfg.banned_headers)
      + check_cl_markdown_tag(doc, spans, cfg.require_markdown_tag)
  )
  if require_footers:
    findings += check_cl_required_footers(
        doc, spans, cfg.required_final_footer_tags
    )
  return findings
