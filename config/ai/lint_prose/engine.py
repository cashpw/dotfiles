"""Composition root orchestrating masking, rules, Vale, and formatting."""

from collections.abc import Mapping, Sequence
import dataclasses
import json
import sys
import types

from . import config as config_loader
from . import mask_blocks
from . import mask_inline
from . import models
from . import rules_patterns

_SEVERITY_ORDER: Mapping[str, int] = types.MappingProxyType(
    {'error': 0, 'warning': 1, 'info': 2}
)
_ORG_PATTERN_SCOPES: frozenset[models.PatternScope] = frozenset({
    models.PatternScope.RAW,
    models.PatternScope.RAW_AND_URLS,
})


def filter_suppressed(
    findings: Sequence[models.Finding],
    doc: models.MaskedDocument,
) -> tuple[models.Finding, ...]:
  """Filters overridable findings suppressed by inline disable/keep comments.

  Args:
    findings: Candidate findings from structural or Vale checks.
    doc: Parsed document containing per-line `LineSuppression` states.

  Returns:
    Tuple of findings that remain active after applying inline suppressions.
  """
  if not doc.suppressions:
    return tuple(findings)
  max_index = len(doc.suppressions) - 1
  kept: list[models.Finding] = []
  for finding in findings:
    if finding.non_overridable:
      kept.append(finding)
      continue
    line_index = max(0, min(finding.line - 1, max_index))
    suppression = doc.suppressions[line_index]
    is_suppressed = (
        (finding.backend == 'vale' and suppression.vale_off)
        or '*' in suppression.disabled_rules
        or finding.rule.lower() in suppression.disabled_rules
    )
    if not is_suppressed:
      kept.append(finding)
  return tuple(kept)


def prepare_vale_input(
    doc: models.MaskedDocument,
    *,
    cl_footer_spans: models.ClFooterSpans | None = None,
) -> str:
  """Prepares text for Vale stdin, optionally blanking CL footers and details.

  Args:
    doc: Parsed masked document.
    cl_footer_spans: Located CL footer spans for `cl-desc` Markdown inputs, or
      None to pass `doc.source_text` unchanged.

  Returns:
    Line-aligned string ready for Vale stdin.
  """
  if cl_footer_spans is None:
    return doc.source_text
  excluded = cl_footer_spans.ignored_indices | cl_footer_spans.footer_indices
  lines: list[str] = []
  for line_index, line in enumerate(doc.source_lines):
    should_blank = (
        line_index in excluded
        or bool(doc.zones[line_index] & models.LineZone.DETAILS)
        or mask_blocks.FOOTER_TAG_RE.match(line.strip()) is not None
    )
    lines.append('' if should_blank else line)
  return '\n'.join(lines)


def _locate_cl_spans_if_needed(
    doc: models.MaskedDocument,
    profile_config: models.ProfileConfig,
    existing_spans: models.ClFooterSpans | None,
) -> models.ClFooterSpans:
  if existing_spans is not None:
    return existing_spans
  return mask_blocks.locate_cl_trailers_and_footers(
      doc.source_lines, profile_config.cl_hygiene.footer_ignore_prefixes
  )


def _run_org_structural(
    doc: models.MaskedDocument,
    compiled_config: models.CompiledConfig,
    *,
    profile: models.ProfileName,
    safety_only: bool,
) -> tuple[models.Finding, ...]:
  """Runs structural and safety checks supported on Org-mode documents."""
  findings: list[models.Finding] = []
  findings.extend(
      rules_patterns.check_pattern_rules(
          doc,
          compiled_config.safety_patterns,
          profile=profile,
          safety_only=safety_only,
          allowed_scopes=_ORG_PATTERN_SCOPES,
      )
  )
  findings.extend(
      rules_patterns.check_pattern_rules(
          doc,
          compiled_config.dismissive_triage_patterns,
          profile=profile,
          safety_only=safety_only,
          allowed_scopes=_ORG_PATTERN_SCOPES,
      )
  )
  if safety_only:
    return filter_suppressed(findings, doc)

  from . import rules_structure  # pylint: disable=g-import-not-at-top

  findings.extend(rules_structure.check_unicode_em_dashes(doc))
  findings.extend(rules_structure.check_invisible_unicode(doc))
  return filter_suppressed(findings, doc)


def _run_markdown_structural(
    doc: models.MaskedDocument,
    compiled_config: models.CompiledConfig,
    *,
    profile: models.ProfileName,
    safety_only: bool,
    cl_footer_spans: models.ClFooterSpans | None = None,
) -> tuple[models.Finding, ...]:
  """Runs structural, pattern, and CL checks on a Markdown document."""
  findings: list[models.Finding] = []
  findings.extend(
      rules_patterns.check_pattern_rules(
          doc,
          compiled_config.safety_patterns,
          profile=profile,
          safety_only=safety_only,
      )
  )
  findings.extend(
      rules_patterns.check_pattern_rules(
          doc,
          compiled_config.dismissive_triage_patterns,
          profile=profile,
          safety_only=safety_only,
      )
  )
  findings.extend(
      rules_patterns.check_shortlink_collisions(
          doc,
          compiled_config.shortlink_collisions,
          profile=profile,
          safety_only=safety_only,
      )
  )

  profile_config = compiled_config.profiles[profile]
  if safety_only:
    if (
        profile == 'cl-desc'
        and profile_config.cl_hygiene.enabled
        and profile_config.cl_hygiene.required_final_footer_tags
    ):
      from . import rules_cl  # pylint: disable=g-import-not-at-top

      spans = _locate_cl_spans_if_needed(doc, profile_config, cl_footer_spans)
      findings.extend(
          rules_cl.check_cl_required_footers(
              doc, spans, profile_config.cl_hygiene.required_final_footer_tags
          )
      )
    return filter_suppressed(findings, doc)

  from . import rules_structure  # pylint: disable=g-import-not-at-top

  findings.extend(
      rules_patterns.check_backticked_prose(
          doc, compiled_config.backticked_prose_patterns, profile=profile
      )
  )
  findings.extend(rules_structure.check_unicode_em_dashes(doc))
  findings.extend(rules_structure.check_unspaced_ascii_em_dashes(doc))
  findings.extend(rules_structure.check_invisible_unicode(doc))
  findings.extend(rules_structure.check_markdown_typography(doc))

  if profile_config.backtick_density.enabled:
    findings.extend(
        rules_structure.check_backtick_density(
            doc, profile_config.backtick_density
        )
    )
  if profile_config.bold_colon_wall.enabled:
    findings.extend(
        rules_structure.check_bold_colon_wall(
            doc, profile_config.bold_colon_wall
        )
    )
  if profile_config.footnote_integrity.enabled:
    if profile_config.footnote_integrity.ban_all:
      findings.extend(rules_structure.check_banned_footnotes(doc))
    else:
      findings.extend(rules_structure.check_footnote_references(doc))
  if profile_config.details_layer.enabled:
    findings.extend(
        rules_structure.check_details_layer(doc, profile_config.details_layer)
    )
  if profile_config.cl_hygiene.enabled:
    from . import rules_cl  # pylint: disable=g-import-not-at-top

    spans = _locate_cl_spans_if_needed(doc, profile_config, cl_footer_spans)
    findings.extend(
        rules_cl.check_cl_hygiene(
            doc, profile_config.cl_hygiene, footer_spans=spans
        )
    )
  return filter_suppressed(findings, doc)


def lint_document(
    doc: models.MaskedDocument,
    compiled_config: models.CompiledConfig,
    *,
    profile: str = 'human-doc',
    safety_only: bool = False,
) -> tuple[models.Finding, ...]:
  """Runs pure in-process structural and safety checks on a masked document.

  Args:
    doc: Parsed `MaskedDocument` (`.org` filenames run Org-mode checks).
    compiled_config: Precompiled `CompiledConfig`.
    profile: Target profile name (`'human-doc'`, `'cl-desc'`, or `'bug'`).
    safety_only: When True, runs only non-overridable safety rules plus
      `'cl-required-footer'` on `'cl-desc'`.

  Returns:
    Tuple of non-suppressed structural findings.

  Raises:
    ValueError: If `profile` is not a supported profile name.
  """
  validated_profile = config_loader.validate_profile(profile)
  if doc.filename.lower().endswith('.org'):
    return _run_org_structural(
        doc,
        compiled_config,
        profile=validated_profile,
        safety_only=safety_only,
    )
  return _run_markdown_structural(
      doc,
      compiled_config,
      profile=validated_profile,
      safety_only=safety_only,
  )


def _make_result(
    profile: models.ProfileName,
    strict: bool,
    findings: Sequence[models.Finding],
    backends: Sequence[str],
    skipped: Mapping[str, str],
) -> models.LintResult:
  """Sorts findings deterministically and builds an immutable `LintResult`."""
  sorted_findings = tuple(
      sorted(
          findings,
          key=lambda finding: (
              finding.file,
              finding.line,
              finding.col,
              _SEVERITY_ORDER.get(finding.severity, 9),
              finding.rule,
              finding.message,
          ),
      )
  )
  failing_severities = ('error', 'warning') if strict else ('error',)
  return models.LintResult(
      profile=profile,
      backends=tuple(backends),
      skipped_backends=types.MappingProxyType(dict(skipped)),
      findings=sorted_findings,
      ok=not any(
          finding.severity in failing_severities for finding in sorted_findings
      ),
  )


def _resolve_execution_config(
    profile: str,
    overlay_dir: str | None,
    injected_config: models.CompiledConfig | None,
    *,
    needs_vale_paths: bool,
) -> tuple[models.ProfileName, models.CompiledConfig, str, str | None]:
  """Validates `profile` and resolves config and Vale directories."""
  validated_profile = config_loader.validate_profile(profile)
  if injected_config is not None:
    base_dir = injected_config.base_dir
    resolved_overlay = injected_config.overlay_dir
    if needs_vale_paths:
      if not base_dir:
        base_dir = config_loader.resolve_base_dir()
      if overlay_dir is not None:
        resolved_overlay = config_loader.resolve_overlay_dir(
            overlay_dir, base_dir
        )
    return (validated_profile, injected_config, base_dir, resolved_overlay)

  base_dir = config_loader.resolve_base_dir()
  resolved_overlay = config_loader.resolve_overlay_dir(overlay_dir, base_dir)
  loaded = config_loader.load_config_resolved(base_dir, resolved_overlay)
  return (validated_profile, loaded, base_dir, resolved_overlay)


def _lint_inputs(
    inputs: Sequence[tuple[str, str]],
    *,
    profile: models.ProfileName,
    compiled_config: models.CompiledConfig,
    strict: bool,
    safety_only: bool,
    use_vale: bool,
    base_dir: str,
    overlay_dir: str | None,
    vale_bin: str | None,
    vale_timeout: float,
) -> models.LintResult:
  """Lints one or more `(filename, text)` pairs with batched Vale staging."""
  profile_config = compiled_config.profiles[profile]
  prepared_docs: list[
      tuple[models.MaskedDocument, bool, models.ClFooterSpans | None]
  ] = []
  all_findings: list[models.Finding] = []
  backends = ['structural']
  skipped: dict[str, str] = {}

  for filename, source_text in inputs:
    is_org = filename.lower().endswith('.org')
    doc = (
        mask_inline.mask_org(source_text, filename)
        if is_org
        else mask_inline.mask_markdown(source_text, filename)
    )
    if not is_org and profile == 'cl-desc':
      cl_spans = mask_blocks.locate_cl_trailers_and_footers(
          doc.source_lines, profile_config.cl_hygiene.footer_ignore_prefixes
      )
    else:
      cl_spans = None
    if is_org:
      doc_findings = _run_org_structural(
          doc, compiled_config, profile=profile, safety_only=safety_only
      )
    else:
      doc_findings = _run_markdown_structural(
          doc,
          compiled_config,
          profile=profile,
          safety_only=safety_only,
          cl_footer_spans=cl_spans,
      )
    all_findings.extend(doc_findings)
    prepared_docs.append((doc, is_org, cl_spans))

  if use_vale and not safety_only:
    from . import vale  # pylint: disable=g-import-not-at-top

    with vale.stage_vale_workspace(
        base_dir=base_dir,
        overlay_dir=overlay_dir,
        disabled_rules=profile_config.vale_disabled_rules,
        vale_bin=vale_bin,
    ) as (vale_session, stage_skip_reason):
      if vale_session is None:
        skipped['vale'] = stage_skip_reason or 'execution_error'
      else:
        vale_ran = False
        for doc, is_org, cl_spans in prepared_docs:
          vale_text = prepare_vale_input(doc, cl_footer_spans=cl_spans)
          outcome = vale.run_vale_with_session(
              vale_session,
              text=vale_text,
              filename=doc.filename,
              extension='.org' if is_org else '.md',
              timeout_s=vale_timeout,
          )
          if outcome.skip_reason is not None:
            skipped['vale'] = outcome.skip_reason
          else:
            vale_ran = True
            all_findings.extend(filter_suppressed(outcome.findings, doc))
        if vale_ran:
          backends.append('vale')

  return _make_result(profile, strict, all_findings, backends, skipped)


def lint_text(
    text: str,
    *,
    filename: str = '<stdin>',
    profile: str = 'human-doc',
    strict: bool = False,
    safety_only: bool = False,
    use_vale: bool = True,
    overlay_dir: str | None = None,
    vale_bin: str | None = None,
    vale_timeout: float = models.DEFAULT_VALE_TIMEOUT_S,
    config: models.CompiledConfig | None = None,
) -> models.LintResult:
  """Lints a single text buffer using structural, safety, and Vale checks.

  Args:
    text: Source document content to lint.
    filename: Logical filename (used in findings; `.org` selects Org mode).
    profile: Profile name (`'human-doc'`, `'cl-desc'`, or `'bug'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale and non-safety structural checks (still
      runs `'cl-required-footer'` when `profile == 'cl-desc'`).
    use_vale: Whether to invoke Vale when `safety_only` is False.
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    vale_bin: Explicit `vale` binary path, or None to auto-discover.
    vale_timeout: Per-invocation Vale subprocess timeout in seconds.
    config: Pre-loaded `CompiledConfig` to reuse, or None to load from disk.

  Returns:
    Aggregated immutable `LintResult`.

  Raises:
    FileNotFoundError: If `profiles.json` or an explicit `overlay_dir` is
      missing.
    ValueError: If `profile` or configuration JSON is invalid.
  """
  validated_profile, compiled, base_dir, resolved_overlay = (
      _resolve_execution_config(
          profile,
          overlay_dir,
          config,
          needs_vale_paths=use_vale and not safety_only,
      )
  )
  return _lint_inputs(
      ((filename, text),),
      profile=validated_profile,
      compiled_config=compiled,
      strict=strict,
      safety_only=safety_only,
      use_vale=use_vale,
      base_dir=base_dir,
      overlay_dir=resolved_overlay,
      vale_bin=vale_bin,
      vale_timeout=vale_timeout,
  )


def lint_files(
    paths: Sequence[str],
    *,
    profile: str = 'human-doc',
    strict: bool = False,
    safety_only: bool = False,
    use_vale: bool = True,
    overlay_dir: str | None = None,
    vale_bin: str | None = None,
    vale_timeout: float = models.DEFAULT_VALE_TIMEOUT_S,
    config: models.CompiledConfig | None = None,
) -> models.LintResult:
  """Lints one or more file paths (`'-'` reads standard input).

  When Vale is enabled, stages a single ephemeral Vale configuration directory
  for the entire batch rather than creating one per file.

  Args:
    paths: Sequence of filesystem paths or `'-'` for stdin; empty defaults to
      `('-',)`
    profile: Profile name (`'human-doc'`, `'cl-desc'`, or `'bug'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale and non-safety structural checks.
    use_vale: Whether to invoke Vale when `safety_only` is False.
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    vale_bin: Explicit `vale` binary path, or None to auto-discover.
    vale_timeout: Per-invocation Vale subprocess timeout in seconds.
    config: Pre-loaded `CompiledConfig` to reuse, or None to load from disk.

  Returns:
    Aggregated immutable `LintResult` across all inputs.

  Raises:
    OSError: If any input file or explicit overlay directory cannot be read.
    ValueError: If `profile` or configuration JSON is invalid.
  """
  validated_profile, compiled, base_dir, resolved_overlay = (
      _resolve_execution_config(
          profile,
          overlay_dir,
          config,
          needs_vale_paths=use_vale and not safety_only,
      )
  )
  inputs: list[tuple[str, str]] = []
  for path in paths or ('-',):
    if path == '-':
      inputs.append(('<stdin>', sys.stdin.read()))
    else:
      with open(path, encoding='utf-8') as file_obj:
        inputs.append((path, file_obj.read()))

  return _lint_inputs(
      inputs,
      profile=validated_profile,
      compiled_config=compiled,
      strict=strict,
      safety_only=safety_only,
      use_vale=use_vale,
      base_dir=base_dir,
      overlay_dir=resolved_overlay,
      vale_bin=vale_bin,
      vale_timeout=vale_timeout,
  )


def format_result_json(result: models.LintResult) -> str:
  """Serializes a `LintResult` to the JSON v1 schema string.

  Args:
    result: Aggregated lint result.

  Returns:
    Pretty-printed JSON string matching schema version `'1'`.
  """
  counts = {'errors': 0, 'warnings': 0, 'info': 0}
  severity_keys = {'error': 'errors', 'warning': 'warnings', 'info': 'info'}
  for finding in result.findings:
    counts[severity_keys.get(finding.severity, 'info')] += 1
  return json.dumps(
      {
          'version': models.SCHEMA_VERSION,
          'profile': result.profile,
          'backends': list(result.backends),
          'skipped_backends': dict(result.skipped_backends),
          'ok': result.ok,
          'counts': counts,
          'findings': [
              dataclasses.asdict(finding) for finding in result.findings
          ],
      },
      indent=2,
  )


def format_result_text(result: models.LintResult) -> str:
  """Formats a `LintResult` as human-readable diagnostic lines.

  Args:
    result: Aggregated lint result.

  Returns:
    Newline-separated diagnostic lines, or empty string when clean.
  """
  lines: list[str] = []
  for finding in result.findings:
    lines.append(
        f'{finding.file}:{finding.line}:{finding.col}: '
        f'{finding.severity.upper()} [{finding.rule}] ({finding.backend}) '
        f'{finding.message}'
    )
    if finding.fix:
      lines.append(f'  fix: {finding.fix}')
  return '\n'.join(lines)
