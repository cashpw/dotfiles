"""Composition root orchestrating masking, rules, Vale, and Harper."""

from collections.abc import Iterable, Iterator, Mapping, Sequence
import dataclasses
import enum
import os
import re
import sys
import types
from typing import TypeVar

from . import config as config_loader
from . import mask_inline
from . import models
from . import rules_patterns

_SEVERITY_ORDER: Mapping[str, int] = types.MappingProxyType(
    {'error': 0, 'warning': 1, 'info': 2}
)
_SYNTAX_OPTIONS: Mapping[str, models.SyntaxOption] = types.MappingProxyType({
    'auto': 'auto',
    'markdown': 'markdown',
    'org': 'org',
    'email': 'email',
    'commit': 'commit',
})
_COMMIT_BASENAMES: frozenset[str] = frozenset({
    'COMMIT_EDITMSG',
    'MERGE_MSG',
    'SQUASH_MSG',
    'TAG_EDITMSG',
})


class _Unset(enum.Enum):
  """Sentinel distinguishing omitted keyword arguments from explicit values."""

  TOKEN = enum.auto()


_UNSET = _Unset.TOKEN
_T = TypeVar('_T')


@dataclasses.dataclass(frozen=True, slots=True)
class LintOptions:
  """Immutable configuration options controlling one `lint_prose` run.

  Attributes:
    profile: Profile name defined in the active config (default: `'human-doc'`).
    syntax: Syntax parser (`'auto'`, `'markdown'`, `'org'`, `'email'`, or
      `'commit'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale, Harper, and non-safety checks (still
      enforces non-overridable `'cl-required-footer'` on `'cl-desc'` unless
      `require_footers=False`).
    require_footers: When False, skips required final footer tag checks on
      `'cl-desc'`.
    use_vale: Whether to invoke Vale when `safety_only` is False.
    use_harper: Whether to invoke Harper CLI when `safety_only` is False.
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    vale_bin: Explicit `vale` binary path, or None to auto-discover.
    vale_timeout_s: Per-invocation Vale subprocess timeout in seconds.
    harper_bin: Explicit `harper-cli` binary path, or None to auto-discover.
    harper_timeout_s: Harper batch subprocess timeout in seconds.
    config: Pre-loaded `CompiledConfig` to reuse, or None to load from disk.
    style_as_info: When True, downgrades advisory voice and style findings to
      `'info'` while keeping safety, leak, and broken-rendering syntax errors at
      `'error'`.
    baseline: Optional maximum count of overridable failing findings allowed
      while keeping `LintResult.ok` True (non-overridable safety errors always
      fail), or None to require zero failing findings.
    disabled_rules: Rule IDs (or comma-separated strings) to suppress; ignored
      for non-overridable safety rules.
    glossary_terms: Repeatable glossary file paths or comma-separated inline
      terms.
    use_user_glossary: When True with `safety_only=False` and Vale, Harper, or
      acronym checks active, auto-loads `~/.config/lint_prose/glossary.txt` (or
      `LINT_PROSE_GLOSSARY_PATH`) and `~/.config/harper-ls/dictionary.txt` if
      present.
    include_stats: When True, populates `LintResult.stats`.
  """

  profile: str = 'human-doc'
  syntax: str = 'auto'
  strict: bool = False
  safety_only: bool = False
  require_footers: bool = True
  use_vale: bool = True
  use_harper: bool = True
  overlay_dir: str | None = None
  vale_bin: str | None = None
  vale_timeout_s: float = models.DEFAULT_VALE_TIMEOUT_S
  harper_bin: str | None = None
  harper_timeout_s: float = models.DEFAULT_HARPER_TIMEOUT_S
  config: models.CompiledConfig | None = None
  style_as_info: bool = False
  baseline: int | None = None
  disabled_rules: Sequence[str] = ()
  glossary_terms: Sequence[str] = ()
  use_user_glossary: bool = True
  include_stats: bool = False


_DEFAULT_LINT_OPTIONS = LintOptions()


def validate_syntax(syntax: str) -> models.SyntaxOption:
  """Validates and narrows a syntax option string."""
  validated = _SYNTAX_OPTIONS.get(syntax)
  if validated is None:
    expected = sorted(models.SUPPORTED_SYNTAXES)
    raise ValueError(f'Unknown syntax {syntax!r}; expected one of {expected}')
  return validated


def resolve_syntax(filename: str, syntax: str = 'auto') -> models.DocSyntax:
  """Resolves an explicit or `'auto'` syntax option into a `DocSyntax`."""
  validated = validate_syntax(syntax)
  if validated != 'auto':
    return validated
  basename = os.path.basename(filename)
  lower_name = basename.lower()
  if lower_name.endswith('.org'):
    return 'org'
  if basename in _COMMIT_BASENAMES or lower_name.endswith('.jjdescription'):
    return 'commit'
  return 'markdown'


def _mask_for_syntax(
    source_text: str, filename: str, doc_syntax: models.DocSyntax
) -> models.MaskedDocument:
  """Parses and masks `source_text` with the masker for `doc_syntax`."""
  match doc_syntax:
    case 'markdown':
      return mask_inline.mask_markdown(source_text, filename)
    case 'org':
      # Deferred so Markdown/CL `--safety-only` runs skip importing Org masking.
      from . import mask_org  # pylint: disable=g-import-not-at-top

      return mask_org.mask_org(source_text, filename)
    case 'email':
      return mask_inline.mask_email(source_text, filename)
    case 'commit':
      return mask_inline.mask_commit(source_text, filename)
    case _:
      raise ValueError(f'Unsupported document syntax: {doc_syntax!r}')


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


def _run_structural(
    doc: models.MaskedDocument,
    compiled_config: models.CompiledConfig,
    *,
    profile: models.ProfileName,
    safety_only: bool,
    cl_footer_spans: models.ClFooterSpans | None = None,
    require_footers: bool = True,
    glossary_terms: Sequence[str] = (),
) -> tuple[models.Finding, ...]:
  """Runs structural, pattern, and CL checks on a masked document."""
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
        require_footers
        and profile == 'cl-desc'
        and cl_cfg.enabled
        and cl_cfg.required_final_footer_tags
    ):
      # Deferred so non-CL `--safety-only` runs skip importing CL rules.
      from . import rules_cl  # pylint: disable=g-import-not-at-top

      if cl_footer_spans is None:
        spans = rules_cl.locate_cl_trailers_and_footers(
            doc.source_lines,
            cl_cfg.footer_ignore_prefixes,
            zones=doc.zones,
            syntax=doc.syntax,
        )
      else:
        spans = cl_footer_spans
      findings.extend(
          rules_cl.check_cl_required_footers(
              doc, spans, cl_cfg.required_final_footer_tags
          )
      )
    return _finalize_structural_findings(findings, doc, profile_config)

  # Deferred to keep `--safety-only` cold-start latency under 10 ms.
  from . import rules_prose  # pylint: disable=g-import-not-at-top
  from . import rules_structure  # pylint: disable=g-import-not-at-top

  findings.extend(
      rules_patterns.check_backticked_prose(
          doc, compiled_config.backticked_prose_patterns, profile=profile
      )
  )
  findings.extend(rules_prose.check_unicode_em_dashes(doc))
  findings.extend(rules_prose.check_unspaced_ascii_em_dashes(doc))
  findings.extend(rules_prose.check_invisible_unicode(doc))
  findings.extend(rules_prose.check_markdown_typography(doc))

  if profile_config.backtick_density.enabled:
    findings.extend(
        rules_prose.check_backtick_density(doc, profile_config.backtick_density)
    )
  if profile_config.bold_colon_wall.enabled:
    findings.extend(
        rules_structure.check_bold_colon_wall(
            doc, profile_config.bold_colon_wall
        )
    )
    if profile_config.bold_colon_wall.warn_whole_paragraph:
      findings.extend(rules_prose.check_whole_paragraph_bold(doc))
  if profile_config.bold_label_echo.enabled:
    findings.extend(rules_structure.check_bold_label_echo(doc))
  if profile_config.nested_list.enabled:
    findings.extend(
        rules_structure.check_nested_bullet_depth(
            doc, profile_config.nested_list
        )
    )
  footnote_mode = profile_config.footnote_integrity.mode
  if footnote_mode is models.FootnoteMode.BAN_ALL:
    findings.extend(rules_structure.check_banned_footnotes(doc))
  elif footnote_mode is models.FootnoteMode.VALIDATE:
    findings.extend(rules_structure.check_footnote_references(doc))
  if profile_config.details_layer.enabled and doc.syntax != 'org':
    findings.extend(
        rules_structure.check_details_layer(doc, profile_config.details_layer)
    )
  if profile_config.acronyms.enabled:
    from . import rules_acronyms  # pylint: disable=g-import-not-at-top

    known_acronyms = compiled_config.known_acronyms
    if glossary_terms:
      known_acronyms = known_acronyms | config_loader.extract_known_acronyms(
          glossary_terms
      )
    findings.extend(
        rules_acronyms.check_unexpanded_acronyms(
            doc,
            profile_config.acronyms,
            known_acronyms=known_acronyms,
        )
    )
  if cl_cfg.enabled:
    # Deferred so non-CL profiles skip importing CL hygiene rules.
    from . import rules_cl  # pylint: disable=g-import-not-at-top

    findings.extend(
        rules_cl.check_cl_hygiene(
            doc,
            cl_cfg,
            footer_spans=cl_footer_spans,
            require_footers=require_footers,
        )
    )
  return _finalize_structural_findings(findings, doc, profile_config)


def lint_document(
    doc: models.MaskedDocument,
    compiled_config: models.CompiledConfig,
    *,
    profile: str = 'human-doc',
    safety_only: bool = False,
    require_footers: bool = True,
    glossary_terms: Sequence[str] = (),
) -> tuple[models.Finding, ...]:
  """Runs pure in-process structural and safety checks on a masked document.

  Args:
    doc: Pre-masked document to lint.
    compiled_config: Compiled linter configuration.
    profile: Profile name defined in `compiled_config` (default: `'human-doc'`).
    safety_only: When True, skips non-safety structural checks (still enforces
      non-overridable `'cl-required-footer'` on `'cl-desc'` unless
      `require_footers=False`).
    require_footers: When False, skips required final footer tag checks on
      `'cl-desc'`, including when `safety_only=True`.
    glossary_terms: Optional extra glossary terms honored by acronym checks.

  Returns:
    Tuple of non-suppressed structural findings.
  """
  validated_profile = config_loader.validate_profile(
      profile, compiled_config.profiles
  )
  return _run_structural(
      doc,
      compiled_config,
      profile=validated_profile,
      safety_only=safety_only,
      require_footers=require_footers,
      glossary_terms=glossary_terms,
  )


def _merge_disabled_rules(
    *rule_lists: Sequence[str],
) -> tuple[str, ...]:
  """Merges rule ID sequences with case-insensitive deduplication."""
  seen_lower: dict[str, str] = {}
  for rules in rule_lists:
    for rule in rules:
      lower = rule.lower()
      if lower not in seen_lower:
        seen_lower[lower] = rule
  return tuple(seen_lower.values())


def _filter_disabled_rules(
    findings: Sequence[models.Finding],
    disabled_lower: frozenset[str],
) -> tuple[models.Finding, ...]:
  """Drops overridable findings matching any rule ID in `disabled_lower`."""
  if not disabled_lower:
    return tuple(findings)
  return tuple(
      finding
      for finding in findings
      if finding.non_overridable or finding.rule.lower() not in disabled_lower
  )


def _finalize_structural_findings(
    findings: Sequence[models.Finding],
    doc: models.MaskedDocument,
    profile_config: models.ProfileConfig,
) -> tuple[models.Finding, ...]:
  """Applies inline suppressions and per-profile disabled rules to findings."""
  suppressed = filter_suppressed(findings, doc)
  if not profile_config.disabled_rules:
    return suppressed
  return _filter_disabled_rules(
      suppressed,
      frozenset(rule.lower() for rule in profile_config.disabled_rules),
  )


def _is_strict_syntax_or_safety(finding: models.Finding) -> bool:
  """Returns True for safety, leak, or broken-rendering syntax findings."""
  return finding.non_overridable or finding.syntax_error


def _apply_style_as_info(
    findings: Sequence[models.Finding],
) -> Sequence[models.Finding]:
  """Downgrades style findings to `'info'`, keeping safety and syntax errors."""
  return tuple(
      finding
      if _is_strict_syntax_or_safety(finding) or finding.severity == 'info'
      else dataclasses.replace(finding, severity='info')
      for finding in findings
  )


def _make_result(
    profile: models.ProfileName,
    strict: bool,
    findings: Sequence[models.Finding],
    backends: Sequence[str],
    skipped: Mapping[str, str],
    *,
    skipped_details: Mapping[str, str] | None = None,
    baseline: int | None = None,
    stats: models.DocumentStats | None = None,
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
  non_overridable_failing = sum(
      1
      for finding in sorted_findings
      if finding.non_overridable and finding.severity in failing
  )
  overridable_failing = sum(
      1
      for finding in sorted_findings
      if not finding.non_overridable and finding.severity in failing
  )
  limit = 0 if baseline is None else baseline
  return models.LintResult(
      profile=profile,
      backends=tuple(backends),
      skipped_backends=types.MappingProxyType(dict(skipped)),
      findings=sorted_findings,
      ok=non_overridable_failing == 0 and overridable_failing <= limit,
      stats=stats,
      skipped_backend_details=types.MappingProxyType(
          dict(skipped_details) if skipped_details else {}
      ),
  )


def _iter_file_sources(
    paths: Sequence[str], *, stdin_filename: str | None = None
) -> Iterator[tuple[str, str]]:
  effective_paths = tuple(paths) or ('-',)
  resolved_stdin = stdin_filename if stdin_filename is not None else '<stdin>'
  for path in effective_paths:
    if path == '-':
      yield (resolved_stdin, sys.stdin.read())
    else:
      with open(path, encoding='utf-8') as file_obj:
        yield (path, file_obj.read())


def _resolve_lint_config(
    *,
    config: models.CompiledConfig | None,
    overlay_dir: str | None,
    needs_vale: bool,
    safety_only: bool = False,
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
  compiled = config_loader.load_config(overlay_dir, load_vocab=not safety_only)
  return (compiled, compiled.base_dir, compiled.overlay_dir)


def _format_vale_failure(
    skip_reason: models.BackendSkipReason, filename: str, detail: str
) -> str:
  cleaned = ' '.join(detail.split())
  if cleaned:
    return f'{skip_reason}: {filename}: {cleaned}'
  return f'{skip_reason}: {filename}'


def _format_harper_failure(
    skip_reason: models.BackendSkipReason, detail: str
) -> str:
  cleaned = ' '.join(detail.split())
  if cleaned:
    return f'{skip_reason}: {cleaned}'
  return skip_reason


def _run_harper_batch(
    prepared_docs: Sequence[
        tuple[models.MaskedDocument, models.ClFooterSpans | None]
    ],
    *,
    dialect: str,
    disabled_rules: Sequence[str],
    overlay_dir: str | None,
    glossary_terms: Sequence[str],
    known_acronyms: Iterable[str],
    use_user_glossary: bool,
    mask_patterns: Sequence[re.Pattern[str]],
    harper_bin: str | None,
    harper_timeout_s: float,
    fallback_bin_names: Sequence[str] = (),
) -> tuple[list[models.Finding], bool, str | None, str]:
  """Runs one batched Harper CLI invocation across all prepared documents."""
  # Deferred so `--safety-only` and `--no-harper` skip subprocess/tempfile.
  from . import harper  # pylint: disable=g-import-not-at-top

  outcome = harper.run_harper_batch(
      prepared_docs,
      dialect=dialect,
      disabled_rules=disabled_rules,
      overlay_dir=overlay_dir,
      glossary_terms=glossary_terms,
      known_acronyms=known_acronyms,
      use_user_glossary=use_user_glossary,
      mask_patterns=mask_patterns,
      harper_bin=harper_bin,
      fallback_bin_names=fallback_bin_names,
      timeout_s=harper_timeout_s,
  )
  if outcome.skip_reason is not None:
    if outcome.skip_reason == 'binary_not_found':
      return ([], False, 'binary_not_found', outcome.detail)
    return (
        [],
        False,
        _format_harper_failure(outcome.skip_reason, outcome.detail),
        '',
    )
  docs_by_file = {doc.filename: doc for doc, _ in prepared_docs}
  grouped: dict[str, list[models.Finding]] = {}
  for finding in outcome.findings:
    grouped.setdefault(finding.file, []).append(finding)
  findings: list[models.Finding] = []
  for filename, doc_findings in grouped.items():
    doc = docs_by_file.get(filename)
    if doc is None:
      findings.extend(doc_findings)
    else:
      findings.extend(filter_suppressed(doc_findings, doc))
  return (findings, True, None, '')


def _run_vale_batch(
    prepared_docs: Sequence[
        tuple[models.MaskedDocument, models.ClFooterSpans | None]
    ],
    *,
    base_dir: str,
    overlay_dir: str | None,
    disabled_rules: Sequence[str],
    glossary_terms: Sequence[str],
    vale_bin: str | None,
    vale_timeout_s: float,
    fallback_bin_names: Sequence[str] = (),
) -> tuple[list[models.Finding], bool, str | None, str]:
  """Stages one Vale workspace and runs Vale across all prepared documents."""
  # Deferred so `--safety-only` and `--no-vale` skip subprocess/tempfile.
  from . import vale  # pylint: disable=g-import-not-at-top

  with vale.stage_vale_workspace(
      base_dir=base_dir,
      overlay_dir=overlay_dir,
      disabled_rules=disabled_rules,
      glossary_terms=glossary_terms,
      vale_bin=vale_bin,
      fallback_bin_names=fallback_bin_names,
  ) as staged:
    if not isinstance(staged, vale.ValeSession):
      detail = (
          vale.describe_rejected_vale_override(vale_bin)
          if staged == 'binary_not_found'
          else ''
      )
      return ([], False, staged, detail)
    findings: list[models.Finding] = []
    vale_ran = False
    failure_notes: list[str] = []
    for doc, cl_spans in prepared_docs:
      outcome = vale.run_vale_with_session(
          staged,
          text=vale.prepare_vale_input(doc, cl_footer_spans=cl_spans),
          filename=doc.filename,
          extension='.org' if doc.syntax == 'org' else '.md',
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
    return (findings, vale_ran, skip_diagnostic, '')


def _or_default(value: _T | _Unset, default: _T) -> _T:
  """Returns `default` when `value` is `_UNSET`, otherwise `value`."""
  return default if isinstance(value, _Unset) else value


def _resolve_lint_options(
    options: LintOptions | None,
    *,
    profile: str | _Unset = _UNSET,
    syntax: str | _Unset = _UNSET,
    strict: bool | _Unset = _UNSET,
    safety_only: bool | _Unset = _UNSET,
    require_footers: bool | _Unset = _UNSET,
    use_vale: bool | _Unset = _UNSET,
    use_harper: bool | _Unset = _UNSET,
    overlay_dir: str | None | _Unset = _UNSET,
    vale_bin: str | None | _Unset = _UNSET,
    vale_timeout_s: float | _Unset = _UNSET,
    harper_bin: str | None | _Unset = _UNSET,
    harper_timeout_s: float | _Unset = _UNSET,
    config: models.CompiledConfig | None | _Unset = _UNSET,
    style_as_info: bool | _Unset = _UNSET,
    baseline: int | None | _Unset = _UNSET,
    disabled_rules: Sequence[str] | _Unset = _UNSET,
    glossary: Sequence[str] | _Unset = _UNSET,
    use_user_glossary: bool | _Unset = _UNSET,
    include_stats: bool | _Unset = _UNSET,
) -> LintOptions:
  """Builds a `LintOptions` from `options` or individual kwargs, rejecting mix."""
  provided = [
      name
      for name, value in (
          ('profile', profile),
          ('syntax', syntax),
          ('strict', strict),
          ('safety_only', safety_only),
          ('require_footers', require_footers),
          ('use_vale', use_vale),
          ('use_harper', use_harper),
          ('overlay_dir', overlay_dir),
          ('vale_bin', vale_bin),
          ('vale_timeout_s', vale_timeout_s),
          ('harper_bin', harper_bin),
          ('harper_timeout_s', harper_timeout_s),
          ('config', config),
          ('style_as_info', style_as_info),
          ('baseline', baseline),
          ('disabled_rules', disabled_rules),
          ('glossary', glossary),
          ('use_user_glossary', use_user_glossary),
          ('include_stats', include_stats),
      )
      if not isinstance(value, _Unset)
  ]
  if options is not None:
    if provided:
      names = ', '.join(sorted(provided))
      raise ValueError(
          f'Cannot specify both options and individual kwargs: {names}.'
      )
    return options
  defaults = _DEFAULT_LINT_OPTIONS
  return LintOptions(
      profile=_or_default(profile, defaults.profile),
      syntax=_or_default(syntax, defaults.syntax),
      strict=_or_default(strict, defaults.strict),
      safety_only=_or_default(safety_only, defaults.safety_only),
      require_footers=_or_default(require_footers, defaults.require_footers),
      use_vale=_or_default(use_vale, defaults.use_vale),
      use_harper=_or_default(use_harper, defaults.use_harper),
      overlay_dir=_or_default(overlay_dir, defaults.overlay_dir),
      vale_bin=_or_default(vale_bin, defaults.vale_bin),
      vale_timeout_s=_or_default(vale_timeout_s, defaults.vale_timeout_s),
      harper_bin=_or_default(harper_bin, defaults.harper_bin),
      harper_timeout_s=_or_default(harper_timeout_s, defaults.harper_timeout_s),
      config=_or_default(config, defaults.config),
      style_as_info=_or_default(style_as_info, defaults.style_as_info),
      baseline=_or_default(baseline, defaults.baseline),
      disabled_rules=_or_default(disabled_rules, defaults.disabled_rules),
      glossary_terms=_or_default(glossary, defaults.glossary_terms),
      use_user_glossary=_or_default(
          use_user_glossary, defaults.use_user_glossary
      ),
      include_stats=_or_default(include_stats, defaults.include_stats),
  )


def _lint_sources(
    sources: Iterable[tuple[str, str]],
    options: LintOptions,
) -> models.LintResult:
  """Resolves config once and lints all `(filename, text)` pairs in a batch."""
  validated_syntax = validate_syntax(options.syntax)
  if options.baseline is not None and (
      isinstance(options.baseline, bool) or options.baseline < 0
  ):
    raise ValueError('--baseline must be a non-negative integer.')
  parsed_disabled = config_loader.parse_disabled_rules(options.disabled_rules)
  needs_vale = options.use_vale and not options.safety_only
  needs_harper = options.use_harper and not options.safety_only
  compiled, base_dir, resolved_overlay = _resolve_lint_config(
      config=options.config,
      overlay_dir=options.overlay_dir,
      needs_vale=needs_vale,
      safety_only=options.safety_only,
  )
  validated_profile = config_loader.validate_profile(
      options.profile, compiled.profiles
  )
  profile_config = compiled.profiles[validated_profile]
  effective_disabled = _merge_disabled_rules(
      profile_config.disabled_rules, parsed_disabled
  )
  disabled_lower = frozenset(rule.lower() for rule in effective_disabled)
  needs_glossary = (
      needs_vale
      or needs_harper
      or (not options.safety_only and profile_config.acronyms.enabled)
  )
  load_user_glossary = needs_glossary and options.use_user_glossary
  if options.glossary_terms or load_user_glossary:
    glossary_terms = config_loader.load_glossary_terms(
        options.glossary_terms, use_user_glossary=load_user_glossary
    )
  else:
    glossary_terms = ()
  prepared_docs: list[
      tuple[models.MaskedDocument, models.ClFooterSpans | None]
  ] = []
  all_findings: list[models.Finding] = []
  backends = ['structural']
  skipped: dict[str, str] = {}
  skipped_details: dict[str, str] = {}

  for filename, source_text in sources:
    doc_syntax = resolve_syntax(filename, validated_syntax)
    doc = _mask_for_syntax(source_text, filename, doc_syntax)
    cl_spans = None
    if validated_profile == 'cl-desc':
      # Deferred so non-CL `--safety-only` runs skip importing CL rules.
      from . import rules_cl  # pylint: disable=g-import-not-at-top

      cl_spans = rules_cl.locate_cl_trailers_and_footers(
          doc.source_lines,
          profile_config.cl_hygiene.footer_ignore_prefixes,
          zones=doc.zones,
          syntax=doc.syntax,
      )
    all_findings.extend(
        _run_structural(
            doc,
            compiled,
            profile=validated_profile,
            safety_only=options.safety_only,
            cl_footer_spans=cl_spans,
            require_footers=options.require_footers,
            glossary_terms=glossary_terms,
        )
    )
    prepared_docs.append((doc, cl_spans))

  if needs_vale:
    vale_disabled = _merge_disabled_rules(
        profile_config.vale_disabled_rules,
        tuple(
            rule
            for rule in effective_disabled
            if '.' in rule and not rule.lower().startswith('harper.')
        ),
    )
    vale_findings, vale_ran, skip_diagnostic, skip_detail = _run_vale_batch(
        prepared_docs,
        base_dir=base_dir,
        overlay_dir=resolved_overlay,
        disabled_rules=vale_disabled,
        glossary_terms=glossary_terms,
        vale_bin=options.vale_bin,
        vale_timeout_s=options.vale_timeout_s,
        fallback_bin_names=compiled.vale_bin_names,
    )
    all_findings.extend(vale_findings)
    if vale_ran:
      backends.append('vale')
    if skip_diagnostic is not None:
      skipped['vale'] = skip_diagnostic
      if skip_detail:
        skipped_details['vale'] = skip_detail

  if needs_harper:
    harper_disabled = (
        *compiled.harper_disabled_rules,
        *profile_config.harper_disabled_rules,
        *(
            rule
            for rule in effective_disabled
            if rule.lower().startswith('harper.')
        ),
    )
    harper_findings, harper_ran, harper_skip, harper_detail = _run_harper_batch(
        prepared_docs,
        dialect=compiled.harper_dialect,
        disabled_rules=harper_disabled,
        overlay_dir=resolved_overlay,
        glossary_terms=glossary_terms,
        known_acronyms=compiled.known_acronyms,
        use_user_glossary=options.use_user_glossary,
        mask_patterns=compiled.harper_mask_patterns,
        harper_bin=options.harper_bin,
        harper_timeout_s=options.harper_timeout_s,
        fallback_bin_names=compiled.harper_bin_names,
    )
    all_findings.extend(harper_findings)
    if harper_ran:
      backends.append('harper')
    if harper_skip is not None:
      skipped['harper'] = harper_skip
      if harper_detail:
        skipped_details['harper'] = harper_detail

  filtered = _filter_disabled_rules(all_findings, disabled_lower)
  final_findings = (
      _apply_style_as_info(filtered) if options.style_as_info else filtered
  )

  stats: models.DocumentStats | None = None
  if options.include_stats:
    from . import prose_ir  # pylint: disable=g-import-not-at-top

    per_doc_metrics = [
        prose_ir.compute_doc_prose_metrics(doc) for doc, _ in prepared_docs
    ]
    stats = prose_ir.summarize_stats(per_doc_metrics, final_findings)

  return _make_result(
      validated_profile,
      options.strict,
      final_findings,
      backends,
      skipped,
      skipped_details=skipped_details,
      baseline=options.baseline,
      stats=stats,
  )


def lint_text(
    text: str,
    *,
    filename: str = '<stdin>',
    options: LintOptions | None = None,
    profile: str | _Unset = _UNSET,
    syntax: str | _Unset = _UNSET,
    strict: bool | _Unset = _UNSET,
    safety_only: bool | _Unset = _UNSET,
    require_footers: bool | _Unset = _UNSET,
    use_vale: bool | _Unset = _UNSET,
    overlay_dir: str | None | _Unset = _UNSET,
    vale_bin: str | None | _Unset = _UNSET,
    vale_timeout_s: float | _Unset = _UNSET,
    config: models.CompiledConfig | None | _Unset = _UNSET,
    disabled_rules: Sequence[str] | _Unset = _UNSET,
    baseline: int | None | _Unset = _UNSET,
    glossary: Sequence[str] | _Unset = _UNSET,
    include_stats: bool | _Unset = _UNSET,
    style_as_info: bool | _Unset = _UNSET,
    use_user_glossary: bool | _Unset = _UNSET,
    use_harper: bool | _Unset = _UNSET,
    harper_bin: str | None | _Unset = _UNSET,
    harper_timeout_s: float | _Unset = _UNSET,
) -> models.LintResult:
  """Lints a single text buffer using structural, Vale, and Harper checks.

  Args:
    text: Source document content to lint.
    filename: Logical filename (used for auto syntax and diagnostics).
    options: Optional frozen `LintOptions` bundle replacing individual keyword
      arguments, or None to build options from individual keyword arguments.
    profile: Profile name defined in the active `config` (default:
      `'human-doc'`).
    syntax: Syntax parser (`'auto'`, `'markdown'`, `'org'`, `'email'`, or
      `'commit'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale, Harper, and non-safety checks (still
      enforces non-overridable `'cl-required-footer'` on `'cl-desc'` unless
      `require_footers=False`).
    require_footers: When False, skips required final footer tag checks on
      `'cl-desc'`.
    use_vale: Whether to invoke Vale when `safety_only` is False.
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    vale_bin: Explicit `vale` binary path, or None to auto-discover.
    vale_timeout_s: Per-invocation Vale subprocess timeout in seconds.
    config: Pre-loaded `CompiledConfig` to reuse, or None to load from disk.
    disabled_rules: Rule IDs (or comma-separated strings) to suppress; ignored
      for non-overridable safety rules.
    baseline: Optional maximum count of overridable failing findings allowed
      while keeping `LintResult.ok` True (non-overridable safety errors always
      fail), or None to require zero failing findings.
    glossary: Repeatable glossary file paths or comma-separated inline terms.
    include_stats: When True, populates `LintResult.stats`.
    style_as_info: When True, downgrades advisory voice and style findings to
      `'info'` while keeping safety, leak, and broken-rendering syntax errors at
      `'error'`.
    use_user_glossary: When True with `safety_only=False` and Vale, Harper, or
      acronym checks active, auto-loads `~/.config/lint_prose/glossary.txt` (or
      `LINT_PROSE_GLOSSARY_PATH`) and `~/.config/harper-ls/dictionary.txt` if
      present.
    use_harper: Whether to invoke Harper CLI when `safety_only` is False.
    harper_bin: Explicit `harper-cli` binary path, or None to auto-discover.
    harper_timeout_s: Harper batch subprocess timeout in seconds.

  Returns:
    Aggregated immutable `LintResult`.

  Raises:
    FileNotFoundError: If `profiles.json`, an explicit `overlay_dir`, or a
      specified glossary file is missing.
    ValueError: If `options` is combined with any individual option keyword
      argument, if `profile`, `syntax`, `baseline`, `disabled_rules`,
      `glossary`, or configuration JSON is invalid, or if both `config` and a
      non-empty `overlay_dir` are provided.
  """
  resolved_options = _resolve_lint_options(
      options,
      profile=profile,
      syntax=syntax,
      strict=strict,
      safety_only=safety_only,
      require_footers=require_footers,
      use_vale=use_vale,
      use_harper=use_harper,
      overlay_dir=overlay_dir,
      vale_bin=vale_bin,
      vale_timeout_s=vale_timeout_s,
      harper_bin=harper_bin,
      harper_timeout_s=harper_timeout_s,
      config=config,
      style_as_info=style_as_info,
      baseline=baseline,
      disabled_rules=disabled_rules,
      glossary=glossary,
      use_user_glossary=use_user_glossary,
      include_stats=include_stats,
  )
  return _lint_sources(((filename, text),), resolved_options)


def lint_files(
    paths: Sequence[str],
    *,
    stdin_filename: str | None = None,
    options: LintOptions | None = None,
    profile: str | _Unset = _UNSET,
    syntax: str | _Unset = _UNSET,
    strict: bool | _Unset = _UNSET,
    safety_only: bool | _Unset = _UNSET,
    require_footers: bool | _Unset = _UNSET,
    use_vale: bool | _Unset = _UNSET,
    overlay_dir: str | None | _Unset = _UNSET,
    vale_bin: str | None | _Unset = _UNSET,
    vale_timeout_s: float | _Unset = _UNSET,
    config: models.CompiledConfig | None | _Unset = _UNSET,
    disabled_rules: Sequence[str] | _Unset = _UNSET,
    baseline: int | None | _Unset = _UNSET,
    glossary: Sequence[str] | _Unset = _UNSET,
    include_stats: bool | _Unset = _UNSET,
    style_as_info: bool | _Unset = _UNSET,
    use_user_glossary: bool | _Unset = _UNSET,
    use_harper: bool | _Unset = _UNSET,
    harper_bin: str | None | _Unset = _UNSET,
    harper_timeout_s: float | _Unset = _UNSET,
) -> models.LintResult:
  """Lints file paths (`'-'` reads stdin), batching Vale and Harper staging.

  Args:
    paths: Filesystem paths or `'-'` for stdin; empty defaults to `('-',)`
    stdin_filename: Optional logical filename for stdin (`'-'`) input, or None
      to label stdin as `'<stdin>'`. Valid only when `paths` resolves to a
      single `'-'` input.
    options: Optional frozen `LintOptions` bundle replacing individual keyword
      arguments, or None to build options from individual keyword arguments.
    profile: Profile name defined in the active `config` (default:
      `'human-doc'`).
    syntax: Syntax parser (`'auto'`, `'markdown'`, `'org'`, `'email'`, or
      `'commit'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale, Harper, and non-safety checks (still
      enforces non-overridable `'cl-required-footer'` on `'cl-desc'` unless
      `require_footers=False`).
    require_footers: When False, skips required final footer tag checks on
      `'cl-desc'`.
    use_vale: Whether to invoke Vale when `safety_only` is False.
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    vale_bin: Explicit `vale` binary path, or None to auto-discover.
    vale_timeout_s: Per-invocation Vale subprocess timeout in seconds.
    config: Pre-loaded `CompiledConfig` to reuse, or None to load from disk.
    disabled_rules: Rule IDs (or comma-separated strings) to suppress; ignored
      for non-overridable safety rules.
    baseline: Optional maximum count of overridable failing findings allowed
      while keeping `LintResult.ok` True (non-overridable safety errors always
      fail), or None to require zero failing findings.
    glossary: Repeatable glossary file paths or comma-separated inline terms.
    include_stats: When True, populates `LintResult.stats`.
    style_as_info: When True, downgrades advisory voice and style findings to
      `'info'` while keeping safety, leak, and broken-rendering syntax errors at
      `'error'`.
    use_user_glossary: When True with `safety_only=False` and Vale, Harper, or
      acronym checks active, auto-loads `~/.config/lint_prose/glossary.txt` (or
      `LINT_PROSE_GLOSSARY_PATH`) and `~/.config/harper-ls/dictionary.txt` if
      present.
    use_harper: Whether to invoke Harper CLI when `safety_only` is False.
    harper_bin: Explicit `harper-cli` binary path, or None to auto-discover.
    harper_timeout_s: Harper batch subprocess timeout in seconds.

  Returns:
    Aggregated immutable `LintResult` across all inputs.

  Raises:
    OSError: If any input file, explicit overlay directory, or glossary file
      cannot be read.
    ValueError: If `options` is combined with any individual option keyword
      argument, if `profile`, `syntax`, `stdin_filename`, `baseline`,
      `disabled_rules`, `glossary`, or configuration JSON is invalid, or if both
      `config` and a non-empty `overlay_dir` are provided.
  """
  resolved_options = _resolve_lint_options(
      options,
      profile=profile,
      syntax=syntax,
      strict=strict,
      safety_only=safety_only,
      require_footers=require_footers,
      use_vale=use_vale,
      use_harper=use_harper,
      overlay_dir=overlay_dir,
      vale_bin=vale_bin,
      vale_timeout_s=vale_timeout_s,
      harper_bin=harper_bin,
      harper_timeout_s=harper_timeout_s,
      config=config,
      style_as_info=style_as_info,
      baseline=baseline,
      disabled_rules=disabled_rules,
      glossary=glossary,
      use_user_glossary=use_user_glossary,
      include_stats=include_stats,
  )
  effective_paths = tuple(paths) or ('-',)
  if stdin_filename is not None:
    if not stdin_filename.strip():
      raise ValueError('--stdin-filename must be a non-empty filename.')
    if effective_paths != ('-',):
      raise ValueError(
          '--stdin-filename can only be used with a single stdin ("-") input.'
      )
  return _lint_sources(
      _iter_file_sources(effective_paths, stdin_filename=stdin_filename),
      resolved_options,
  )
