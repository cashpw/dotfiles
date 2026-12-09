"""Composition root orchestrating masking, rules, Vale, and formatting."""

from collections.abc import Iterable, Iterator, Mapping, Sequence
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


def filter_suppressed(
    findings: Sequence[models.Finding], doc: models.MaskedDocument
) -> tuple[models.Finding, ...]:
  """Filters overridable findings suppressed by inline disable/keep comments."""
  if not doc.suppressions:
    return tuple(findings)
  max_index = len(doc.suppressions) - 1
  kept: list[models.Finding] = []
  for finding in findings:
    if finding.non_overridable:
      kept.append(finding)
      continue
    suppression = doc.suppressions[max(0, min(finding.line - 1, max_index))]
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
  """Prepares text for Vale stdin, blanking CL footers and `<details>`.

  Args:
    doc: Masked document to prepare for Vale.
    cl_footer_spans: Located CL trailer/footer spans, or None to return
      `doc.source_text` unchanged without blanking `<details>` or footers.

  Returns:
    Text buffer to pass on Vale stdin.
  """
  if cl_footer_spans is None:
    return doc.source_text
  excluded = cl_footer_spans.ignored_indices | cl_footer_spans.footer_indices
  lines: list[str] = []
  for line_index, line in enumerate(doc.source_lines):
    should_blank = (
        line_index in excluded
        or bool(doc.zones[line_index] & models.LineZone.DETAILS)
        or bool(mask_blocks.FOOTER_TAG_RE.match(line.strip()))
    )
    lines.append('' if should_blank else line)
  return '\n'.join(lines)


def _run_org_structural(
    doc: models.MaskedDocument,
    compiled_config: models.CompiledConfig,
    *,
    profile: models.ProfileName,
    safety_only: bool,
) -> tuple[models.Finding, ...]:
  """Runs structural and safety checks supported on Org-mode documents."""
  pattern_rules = (
      *compiled_config.safety_patterns,
      *compiled_config.dismissive_triage_patterns,
  )
  findings = list(
      rules_patterns.check_pattern_rules(
          doc,
          pattern_rules,
          profile=profile,
          safety_only=safety_only,
      )
  )
  if not safety_only:
    # Deferred to keep `--safety-only` cold-start latency under 10 ms.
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
  pattern_rules = (
      *compiled_config.safety_patterns,
      *compiled_config.dismissive_triage_patterns,
  )
  findings = list(
      rules_patterns.check_pattern_rules(
          doc, pattern_rules, profile=profile, safety_only=safety_only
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
  cl_cfg = profile_config.cl_hygiene
  if safety_only:
    if (
        profile == 'cl-desc'
        and cl_cfg.enabled
        and cl_cfg.required_final_footer_tags
    ):
      # Deferred so non-CL `--safety-only` runs skip importing CL rules.
      from . import rules_cl  # pylint: disable=g-import-not-at-top

      if cl_footer_spans is None:
        spans = mask_blocks.locate_cl_trailers_and_footers(
            doc.source_lines, cl_cfg.footer_ignore_prefixes
        )
      else:
        spans = cl_footer_spans
      findings.extend(
          rules_cl.check_cl_required_footers(
              doc, spans, cl_cfg.required_final_footer_tags
          )
      )
    return filter_suppressed(findings, doc)

  # Deferred to keep `--safety-only` cold-start latency under 10 ms.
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
  footnote_mode = profile_config.footnote_integrity.mode
  if footnote_mode is models.FootnoteMode.BAN_ALL:
    findings.extend(rules_structure.check_banned_footnotes(doc))
  elif footnote_mode is models.FootnoteMode.VALIDATE:
    findings.extend(rules_structure.check_footnote_references(doc))
  if profile_config.details_layer.enabled:
    findings.extend(
        rules_structure.check_details_layer(doc, profile_config.details_layer)
    )
  if cl_cfg.enabled:
    # Deferred so non-CL profiles skip importing CL hygiene rules.
    from . import rules_cl  # pylint: disable=g-import-not-at-top

    findings.extend(
        rules_cl.check_cl_hygiene(doc, cl_cfg, footer_spans=cl_footer_spans)
    )
  return filter_suppressed(findings, doc)


def lint_document(
    doc: models.MaskedDocument,
    compiled_config: models.CompiledConfig,
    *,
    profile: str = 'human-doc',
    safety_only: bool = False,
) -> tuple[models.Finding, ...]:
  """Runs pure in-process structural and safety checks on a masked document."""
  validated_profile = config_loader.validate_profile(profile)
  if doc.filename.lower().endswith('.org'):
    return _run_org_structural(
        doc, compiled_config, profile=validated_profile, safety_only=safety_only
    )
  return _run_markdown_structural(
      doc, compiled_config, profile=validated_profile, safety_only=safety_only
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
  failing = ('error', 'warning') if strict else ('error',)
  return models.LintResult(
      profile=profile,
      backends=tuple(backends),
      skipped_backends=types.MappingProxyType(dict(skipped)),
      findings=sorted_findings,
      ok=not any(finding.severity in failing for finding in sorted_findings),
  )


def _iter_file_sources(paths: Sequence[str]) -> Iterator[tuple[str, str]]:
  for path in paths or ('-',):
    if path == '-':
      yield ('<stdin>', sys.stdin.read())
    else:
      with open(path, encoding='utf-8') as file_obj:
        yield (path, file_obj.read())


def _resolve_lint_config(
    *,
    config: models.CompiledConfig | None,
    overlay_dir: str | None,
    needs_vale: bool,
) -> tuple[models.CompiledConfig, str, str | None]:
  """Resolves active `CompiledConfig`, base directory, and overlay directory."""
  if config is not None:
    if overlay_dir:
      raise ValueError(
          'Cannot specify both config and overlay_dir; pass overlay_dir to '
          'load_config() instead.'
      )
    base_dir = config.base_dir
    if needs_vale and not base_dir:
      base_dir = config_loader.resolve_base_dir()
    return (config, base_dir, config.overlay_dir)
  compiled = config_loader.load_config(overlay_dir)
  return (compiled, compiled.base_dir, compiled.overlay_dir)


def _format_vale_failure(
    skip_reason: models.ValeSkipReason, filename: str, detail: str
) -> str:
  cleaned = ' '.join(detail.split())
  if cleaned:
    return f'{skip_reason}: {filename}: {cleaned}'
  return f'{skip_reason}: {filename}'


def _run_vale_batch(
    prepared_docs: Sequence[
        tuple[models.MaskedDocument, bool, models.ClFooterSpans | None]
    ],
    *,
    base_dir: str,
    overlay_dir: str | None,
    disabled_rules: Sequence[str],
    vale_bin: str | None,
    vale_timeout_s: float,
) -> tuple[list[models.Finding], bool, str | None]:
  """Stages one Vale workspace and runs Vale across all prepared documents."""
  # Deferred so `--safety-only` and `--no-vale` skip subprocess/tempfile.
  from . import vale  # pylint: disable=g-import-not-at-top

  with vale.stage_vale_workspace(
      base_dir=base_dir,
      overlay_dir=overlay_dir,
      disabled_rules=disabled_rules,
      vale_bin=vale_bin,
  ) as staged:
    if not isinstance(staged, vale.ValeSession):
      return ([], False, staged)
    findings: list[models.Finding] = []
    vale_ran = False
    failure_notes: list[str] = []
    for doc, is_org, cl_spans in prepared_docs:
      outcome = vale.run_vale_with_session(
          staged,
          text=prepare_vale_input(doc, cl_footer_spans=cl_spans),
          filename=doc.filename,
          extension='.org' if is_org else '.md',
          timeout_s=vale_timeout_s,
      )
      if outcome.skip_reason is not None:
        failure_notes.append(
            _format_vale_failure(
                outcome.skip_reason, doc.filename, outcome.detail
            )
        )
        if outcome.skip_reason == 'execution_error':
          break
      else:
        vale_ran = True
        findings.extend(filter_suppressed(outcome.findings, doc))
    skip_diagnostic = '; '.join(failure_notes) if failure_notes else None
    return (findings, vale_ran, skip_diagnostic)


def _lint_sources(
    sources: Iterable[tuple[str, str]],
    *,
    profile: str,
    strict: bool,
    safety_only: bool,
    use_vale: bool,
    overlay_dir: str | None,
    vale_bin: str | None,
    vale_timeout_s: float,
    config: models.CompiledConfig | None,
) -> models.LintResult:
  """Resolves config once and lints all `(filename, text)` pairs in a batch."""
  validated_profile = config_loader.validate_profile(profile)
  needs_vale = use_vale and not safety_only
  compiled, base_dir, resolved_overlay = _resolve_lint_config(
      config=config, overlay_dir=overlay_dir, needs_vale=needs_vale
  )
  profile_config = compiled.profiles[validated_profile]
  prepared_docs: list[
      tuple[models.MaskedDocument, bool, models.ClFooterSpans | None]
  ] = []
  all_findings: list[models.Finding] = []
  backends = ['structural']
  skipped: dict[str, str] = {}

  for filename, source_text in sources:
    is_org = filename.lower().endswith('.org')
    if is_org:
      doc = mask_inline.mask_org(source_text, filename)
      cl_spans = None
      all_findings.extend(
          _run_org_structural(
              doc, compiled, profile=validated_profile, safety_only=safety_only
          )
      )
    else:
      doc = mask_inline.mask_markdown(source_text, filename)
      cl_spans = None
      if validated_profile == 'cl-desc':
        cl_spans = mask_blocks.locate_cl_trailers_and_footers(
            doc.source_lines, profile_config.cl_hygiene.footer_ignore_prefixes
        )
      all_findings.extend(
          _run_markdown_structural(
              doc,
              compiled,
              profile=validated_profile,
              safety_only=safety_only,
              cl_footer_spans=cl_spans,
          )
      )
    prepared_docs.append((doc, is_org, cl_spans))

  if needs_vale:
    vale_findings, vale_ran, skip_diagnostic = _run_vale_batch(
        prepared_docs,
        base_dir=base_dir,
        overlay_dir=resolved_overlay,
        disabled_rules=profile_config.vale_disabled_rules,
        vale_bin=vale_bin,
        vale_timeout_s=vale_timeout_s,
    )
    all_findings.extend(vale_findings)
    if vale_ran:
      backends.append('vale')
    if skip_diagnostic is not None:
      skipped['vale'] = skip_diagnostic

  return _make_result(
      validated_profile, strict, all_findings, backends, skipped
  )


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
    vale_timeout_s: float = models.DEFAULT_VALE_TIMEOUT_S,
    config: models.CompiledConfig | None = None,
) -> models.LintResult:
  """Lints a single text buffer using structural, safety, and Vale checks.

  Args:
    text: Source document content to lint.
    filename: Logical filename (`.org` selects Org mode).
    profile: Profile name (`'human-doc'`, `'cl-desc'`, or `'bug'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale and non-safety checks (still enforces
      non-overridable `'cl-required-footer'` on `'cl-desc'`).
    use_vale: Whether to invoke Vale when `safety_only` is False.
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    vale_bin: Explicit `vale` binary path, or None to auto-discover.
    vale_timeout_s: Per-invocation Vale subprocess timeout in seconds.
    config: Pre-loaded `CompiledConfig` to reuse, or None to load from disk.

  Returns:
    Aggregated immutable `LintResult`.

  Raises:
    FileNotFoundError: If `profiles.json` or an explicit `overlay_dir` is
      missing.
    ValueError: If `profile` or configuration JSON is invalid, or if both
      `config` and a non-empty `overlay_dir` are provided.
  """
  return _lint_sources(
      ((filename, text),),
      profile=profile,
      strict=strict,
      safety_only=safety_only,
      use_vale=use_vale,
      overlay_dir=overlay_dir,
      vale_bin=vale_bin,
      vale_timeout_s=vale_timeout_s,
      config=config,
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
    config: models.CompiledConfig | None = None,
) -> models.LintResult:
  """Lints one or more file paths (`'-'` reads stdin), batching Vale staging.

  Args:
    paths: Filesystem paths or `'-'` for stdin; empty defaults to `('-',)`
    profile: Profile name (`'human-doc'`, `'cl-desc'`, or `'bug'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale and non-safety checks (still enforces
      non-overridable `'cl-required-footer'` on `'cl-desc'`).
    use_vale: Whether to invoke Vale when `safety_only` is False.
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    vale_bin: Explicit `vale` binary path, or None to auto-discover.
    config: Pre-loaded `CompiledConfig` to reuse, or None to load from disk.

  Returns:
    Aggregated immutable `LintResult` across all inputs.

  Raises:
    OSError: If any input file or explicit overlay directory cannot be read.
    ValueError: If `profile` or configuration JSON is invalid, or if both
      `config` and a non-empty `overlay_dir` are provided.
  """
  return _lint_sources(
      _iter_file_sources(paths),
      profile=profile,
      strict=strict,
      safety_only=safety_only,
      use_vale=use_vale,
      overlay_dir=overlay_dir,
      vale_bin=vale_bin,
      vale_timeout_s=models.DEFAULT_VALE_TIMEOUT_S,
      config=config,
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
