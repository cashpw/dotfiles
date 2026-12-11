"""Hot-path pure pattern, backticked-prose, and shortlink collision checks."""

from collections.abc import Sequence, Set

from . import models


def _blank_lines_in_zone(
    lines: Sequence[str],
    zones: Sequence[models.LineZone],
    mask_zone: models.LineZone,
) -> str:
  return '\n'.join(
      ' ' * len(line) if (zone & mask_zone) else line
      for line, zone in zip(lines, zones, strict=True)
  )


def build_scoped_text(
    doc: models.MaskedDocument, scope: models.PatternScope
) -> str:
  """Returns line-aligned text masked to the validated `PatternScope`."""
  match scope:
    case models.PatternScope.RAW:
      return '\n'.join(doc.source_lines)
    case models.PatternScope.RAW_AND_URLS:
      return '\n'.join(doc.uncommented_lines)
    case models.PatternScope.PROSE:
      return doc.prose_text
    case models.PatternScope.ABOVE_DETAILS:
      return _blank_lines_in_zone(
          doc.uncommented_lines, doc.zones, models.LineZone.DETAILS
      )
    case models.PatternScope.ABOVE_DETAILS_PROSE:
      return _blank_lines_in_zone(
          doc.prose_lines, doc.zones, models.LineZone.DETAILS
      )
    case models.PatternScope.NON_FOR_AGENTS:
      return _blank_lines_in_zone(
          doc.uncommented_lines, doc.zones, models.LineZone.FOR_AGENTS
      )
    case _:
      raise ValueError(f'Unsupported pattern scope: {scope!r}')


def check_pattern_rules(
    doc: models.MaskedDocument,
    rules: Sequence[models.CompiledPatternRule],
    *,
    profile: models.ProfileName,
    safety_only: bool,
    allowed_scopes: Set[models.PatternScope] | None = None,
) -> tuple[models.Finding, ...]:
  """Evaluates precompiled data-driven regex rules against scoped views.

  Args:
    doc: Masked document to scan.
    rules: Precompiled pattern rules to evaluate.
    profile: Active lint profile name.
    safety_only: When True, skips rules with `non_overridable=False`.
    allowed_scopes: Optional subset of `PatternScope` values to run, or None to
      permit all pattern scopes.

  Returns:
    Tuple of structural findings produced by matching rules.
  """
  findings: list[models.Finding] = []
  scoped_texts: dict[models.PatternScope, str] = {}
  for rule in rules:
    if safety_only and not rule.non_overridable:
      continue
    if rule.profiles is not None and profile not in rule.profiles:
      continue
    if allowed_scopes is not None and rule.scope not in allowed_scopes:
      continue
    scoped_text = scoped_texts.get(rule.scope)
    if scoped_text is None:
      scoped_text = build_scoped_text(doc, rule.scope)
      scoped_texts[rule.scope] = scoped_text
    for match in rule.regex.finditer(scoped_text):
      line_number, column = doc.offset_to_line_col(match.start())
      findings.append(
          models.Finding(
              file=doc.filename,
              line=line_number,
              col=column,
              rule=rule.rule,
              severity=rule.severity,
              backend='structural',
              match=match.group(0)[:60],
              message=rule.message,
              fix=rule.fix,
              non_overridable=rule.non_overridable,
              syntax_error=rule.syntax_error,
          )
      )
  return tuple(findings)


def check_backticked_prose(
    doc: models.MaskedDocument,
    rules: Sequence[models.CompiledBacktickRule],
    *,
    profile: models.ProfileName,
) -> tuple[models.Finding, ...]:
  """Flags inline code spans whose full content matches plain-prose terms."""
  active_rules = tuple(
      rule
      for rule in rules
      if rule.profiles is None or profile in rule.profiles
  )
  if not active_rules or not doc.code_spans:
    return ()

  skip_zones = models.LineZone.FOR_AGENTS | models.NON_PROSE
  findings: list[models.Finding] = []
  for span in doc.code_spans:
    stripped = span.content.strip()
    if not stripped or (doc.zones[span.line - 1] & skip_zones):
      continue
    for rule in active_rules:
      if rule.regex.fullmatch(stripped):
        findings.append(
            models.Finding(
                file=doc.filename,
                line=span.line,
                col=span.col,
                rule='backticked-prose',
                severity=rule.severity,
                backend='structural',
                match=span.content,
                message=rule.message,
                fix=rule.fix,
                non_overridable=rule.non_overridable,
            )
        )
        break
  return tuple(findings)


def check_shortlink_collisions(
    doc: models.MaskedDocument,
    collision_config: models.ShortlinkCollisionConfig | None,
    *,
    profile: models.ProfileName,
    safety_only: bool,
) -> tuple[models.Finding, ...]:
  """Flags unbackticked relative paths colliding with shortlink prefixes.

  Args:
    doc: Masked document to scan.
    collision_config: Precompiled shortlink collision settings, or None to skip
      the check and return an empty tuple.
    profile: Active lint profile name.
    safety_only: When True, skips the check unless `non_overridable` is True.

  Returns:
    Tuple of `'shortlink-collisions'` findings outside `<details>` blocks.
  """
  if (
      collision_config is None
      or (safety_only and not collision_config.non_overridable)
      or profile not in collision_config.profiles
  ):
    return ()

  findings: list[models.Finding] = []
  for line_index, line in enumerate(doc.prose_lines):
    if doc.zones[line_index] & models.LineZone.DETAILS:
      continue
    for match in collision_config.regex.finditer(line):
      token = match.group(0)
      findings.append(
          models.Finding(
              file=doc.filename,
              line=line_index + 1,
              col=match.start() + 1,
              rule='shortlink-collisions',
              severity=collision_config.severity,
              backend='structural',
              match=token,
              message=(
                  f'Unbackticked path "{token}" collides with an auto-linked '
                  'shortlink prefix.'
              ),
              fix=f'Wrap `{token}` in backticks or move it inside <details>.',
              non_overridable=collision_config.non_overridable,
              syntax_error=True,
          )
      )
  return tuple(findings)
