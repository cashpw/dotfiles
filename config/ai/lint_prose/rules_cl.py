"""Pure CL description hygiene and required footer checks."""

from collections.abc import Sequence, Set

from . import mask_blocks
from . import models


def _last_nonblank_line_number(source_lines: Sequence[str]) -> int:
  line_number = len(source_lines)
  while line_number > 1 and not source_lines[line_number - 1].strip():
    line_number -= 1
  return max(1, line_number)


def check_cl_subject(
    doc: models.MaskedDocument,
    max_subject_len: int,
) -> tuple[models.Finding, ...]:
  """Checks line 1 subject plain text, trailing period, and max length."""
  if not doc.source_lines:
    return ()
  subject = doc.source_lines[0].rstrip()
  if not subject:
    return ()

  findings: list[models.Finding] = []
  backtick_pos = subject.find('`')
  if backtick_pos != -1:
    findings.append(
        models.Finding(
            file=doc.filename,
            line=1,
            col=backtick_pos + 1,
            rule='cl-hygiene',
            severity='error',
            backend='structural',
            match='`',
            message='Subject line must be plain text without backticks.',
            fix='Remove backticks from line 1.',
        )
    )
  if subject.endswith('.'):
    findings.append(
        models.Finding(
            file=doc.filename,
            line=1,
            col=len(subject),
            rule='cl-hygiene',
            severity='error',
            backend='structural',
            match='.',
            message='Subject line must not end with a trailing period.',
            fix='Drop the trailing period on line 1.',
        )
    )
  if len(subject) > max_subject_len:
    findings.append(
        models.Finding(
            file=doc.filename,
            line=1,
            col=max_subject_len + 1,
            rule='cl-hygiene',
            severity='warning',
            backend='structural',
            match=subject[max_subject_len:],
            message=(
                f'Subject line is {len(subject)} characters '
                f'(max {max_subject_len}).'
            ),
            fix=f'Shorten line 1 to <= {max_subject_len} characters.',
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
  findings: list[models.Finding] = []
  base_indent: int | None = None

  for line_index, line in enumerate(doc.uncommented_lines):
    stripped = line.strip()
    skip_line = (
        bool(
            doc.zones[line_index]
            & (models.CODE_OR_FRONTMATTER | models.LineZone.DETAILS)
        )
        or line_index in excluded
        or not stripped
    )
    if skip_line:
      base_indent = None
      continue

    atx_match = mask_blocks.ATX_HEADING_RE.match(line)
    candidate = (
        atx_match.group(2).strip() if atx_match is not None else stripped
    )
    if (
        len(candidate) > 4
        and candidate.startswith('**')
        and candidate.endswith('**')
    ):
      candidate = candidate[2:-2].strip()
    if candidate.lower() in banned_headers:
      findings.append(
          models.Finding(
              file=doc.filename,
              line=line_index + 1,
              col=1,
              rule='cl-hygiene',
              severity='error',
              backend='structural',
              match=stripped,
              message=f'Avoid boilerplate CL section header "{stripped}".',
              fix='State the motivation and behavior directly in prose.',
          )
      )

    item_match = mask_blocks.LIST_ANY_ITEM_RE.match(line)
    if item_match is not None:
      indent = len(item_match.group(1).replace('\t', '  '))
      is_nested = indent >= 2 or (
          base_indent is not None and indent > base_indent
      )
      if base_indent is None and not is_nested:
        base_indent = indent
      if is_nested:
        findings.append(
            models.Finding(
                file=doc.filename,
                line=line_index + 1,
                col=1,
                rule='cl-hygiene',
                severity='error',
                backend='structural',
                match=stripped[:40],
                message='Nested bullets are disallowed in CL descriptions.',
                fix='Flatten to a single bullet level or separate paragraphs.',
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
          if line_index not in excluded and bool(zone & markdown_zones)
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
      models.Finding(
          file=doc.filename,
          line=min(markdown_lines),
          col=1,
          rule='cl-hygiene',
          severity='error',
          backend='structural',
          match=require_markdown_tag,
          message=(
              f'Markdown formatting requires "{require_markdown_tag}" '
              'in the footer block.'
          ),
          fix=f'Add "{require_markdown_tag}" to the CL description footer.',
      ),
  )


def check_cl_required_footers(
    doc: models.MaskedDocument,
    footer_spans: models.ClFooterSpans,
    required_tags: Sequence[str],
) -> tuple[models.Finding, ...]:
  """Flags overlay-required footer tags absent from the final footer block.

  Emits the stable `'cl-required-footer'` rule ID with `non_overridable=False`
  so hooks can gate upload/mail commands in `safety_only=True` mode without
  running unrelated structural checks or matching English messages.

  Args:
    doc: Parsed masked document.
    footer_spans: Located CL trailers and final footer block.
    required_tags: Footer tag literals required at the bottom of the CL.

  Returns:
    Tuple of `'cl-required-footer'` findings.
  """
  if not required_tags or not doc.source_lines:
    return ()
  last_line_number = _last_nonblank_line_number(doc.source_lines)
  return tuple(
      models.Finding(
          file=doc.filename,
          line=last_line_number,
          col=1,
          rule='cl-required-footer',
          severity='error',
          backend='structural',
          match=tag,
          message=(
              f'Missing required final footer tag "{tag}" at bottom of CL '
              'description.'
          ),
          fix=f'Place "{tag}" in the final footer tag block.',
          non_overridable=False,
      )
      for tag in required_tags
      if tag not in footer_spans.footer_values
  )


def check_cl_hygiene(
    doc: models.MaskedDocument,
    cfg: models.ClHygieneConfig,
    footer_spans: models.ClFooterSpans | None = None,
) -> tuple[models.Finding, ...]:
  """Runs all CL description hygiene checks (subject, body, tag, footers).

  Args:
    doc: Parsed masked document.
    cfg: Compiled `ClHygieneConfig` for this profile.
    footer_spans: Precomputed CL footer spans, or None to compute them here.

  Returns:
    Combined tuple of `'cl-hygiene'` and `'cl-required-footer'` findings.
  """
  if not doc.source_lines:
    return ()
  if footer_spans is None:
    spans = mask_blocks.locate_cl_trailers_and_footers(
        doc.source_lines, cfg.footer_ignore_prefixes
    )
  else:
    spans = footer_spans
  return (
      check_cl_subject(doc, cfg.max_subject_len)
      + check_cl_body_structure(doc, spans, cfg.banned_headers)
      + check_cl_markdown_tag(doc, spans, cfg.require_markdown_tag)
      + check_cl_required_footers(doc, spans, cfg.required_final_footer_tags)
  )
