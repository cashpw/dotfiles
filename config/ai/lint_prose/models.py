"""Core immutable data models, zone flags, and configuration types."""

import bisect
from collections.abc import Mapping
import dataclasses
import enum
import re
import types
from typing import Literal, TypeAlias

SCHEMA_VERSION = '1'
SUPPORTED_PROFILES: frozenset[str] = frozenset({
    'human-doc',
    'cl-desc',
    'bug',
    'non-technical',
    'chat',
    'review',
    'agent-spec',
    'notes',
})
SUPPORTED_SYNTAXES: frozenset[str] = frozenset(
    {'auto', 'markdown', 'org', 'email', 'commit'}
)
DEFAULT_VALE_TIMEOUT_S = 5.0
DEFAULT_HARPER_TIMEOUT_S = 5.0

Severity: TypeAlias = Literal['error', 'warning', 'info']
Backend: TypeAlias = str
ProfileName: TypeAlias = str
DocSyntax: TypeAlias = Literal['markdown', 'org', 'email', 'commit']
SyntaxOption: TypeAlias = Literal['auto', 'markdown', 'org', 'email', 'commit']
JsonObject: TypeAlias = Mapping[str, object]
BackendSkipReason: TypeAlias = Literal[
    'binary_not_found',
    'styles_not_found',
    'timeout',
    'execution_error',
    'invalid_json',
]


class LineZone(enum.IntFlag):
  """Per-line document structural zone bitmask (excludes directives)."""

  NONE = 0
  FRONTMATTER = enum.auto()
  FENCE = enum.auto()
  HORIZONTAL_RULE = enum.auto()
  SETEXT_UNDERLINE = enum.auto()
  TABLE = enum.auto()
  FOOTNOTE = enum.auto()
  APPENDIX = enum.auto()
  FOR_AGENTS = enum.auto()
  TOP_METADATA = enum.auto()
  DETAILS = enum.auto()
  NOEXPORT = enum.auto()
  QUOTE = enum.auto()
  HEADING = enum.auto()
  LIST_ITEM = enum.auto()


CODE_OR_FRONTMATTER = LineZone.FRONTMATTER | LineZone.FENCE
NON_PROSE = (
    CODE_OR_FRONTMATTER
    | LineZone.HORIZONTAL_RULE
    | LineZone.SETEXT_UNDERLINE
    | LineZone.NOEXPORT
    | LineZone.QUOTE
)


class PatternScope(str, enum.Enum):
  """Line-aligned document view scanned by a data-driven pattern rule.

  Scope mask matrix:
    - RAW: `source_lines` (includes frontmatter, fences, and HTML comments).
    - RAW_AND_URLS: `uncommented_lines` (excludes frontmatter, fences, and
      HTML comments; retains inline code spans and URLs).
    - PROSE: `prose_lines` (excludes inline code spans, link destinations,
      bare URLs, horizontal rules, and table separators).
    - ABOVE_DETAILS: `uncommented_lines` with `LineZone.DETAILS` blanked.
    - ABOVE_DETAILS_PROSE: `prose_lines` with `LineZone.DETAILS` blanked.
    - NON_FOR_AGENTS: `uncommented_lines` with `LineZone.FOR_AGENTS` blanked.
  """

  RAW = 'raw'
  RAW_AND_URLS = 'raw_and_urls'
  PROSE = 'prose'
  ABOVE_DETAILS = 'above_details'
  ABOVE_DETAILS_PROSE = 'above_details_prose'
  NON_FOR_AGENTS = 'non_for_agents'


@dataclasses.dataclass(frozen=True, slots=True)
class LineSuppression:
  """Inline directive suppression state active on one source line."""

  disabled_rules: frozenset[str] = frozenset()
  vale_off: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class CodeSpan:
  """An inline code or verbatim span (1-based line and column)."""

  line: int
  col: int
  content: str


_EMPTY_SPANS: Mapping[int, tuple[CodeSpan, ...]] = types.MappingProxyType({})
_EMPTY_COLS: Mapping[int, tuple[int, ...]] = types.MappingProxyType({})
_EMPTY_SKIP_DETAILS: Mapping[str, str] = types.MappingProxyType({})


@dataclasses.dataclass(frozen=True, slots=True)
class LinkDestination:
  """A parsed link destination or bare URL (1-based line and col)."""

  url: str
  line: int
  col: int
  is_markdown_link: bool = False
  is_bare: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class Heading:
  """A parsed Markdown or Org section heading (1-based line number).

  Attributes:
    line: 1-based line number of the heading line.
    level: Heading depth (1-6 for Markdown ATX, 1-2 for Setext, 1+ for Org).
    text: Cleaned heading title text (markers and Org TODO/priority/tags
      stripped).
    raw: Original uncommented heading line text.
  """

  line: int
  level: int
  text: str
  raw: str


@dataclasses.dataclass(frozen=True, slots=True)
class SourceDocument:
  """Stage 1 masker input containing split lines and line-start offsets."""

  filename: str
  source_text: str
  source_lines: tuple[str, ...]
  line_starts: tuple[int, ...]


@dataclasses.dataclass(frozen=True, slots=True)
class BlockMaskedDocument:
  """Stage 2 masker output after frontmatter, fences, and HTML comments."""

  source: SourceDocument
  uncommented_lines: tuple[str, ...]
  zones: tuple[LineZone, ...]
  suppressions: tuple[LineSuppression, ...]


@dataclasses.dataclass(frozen=True, slots=True)
class InlineMaskedDocument:
  """Stage 3 masker output after tables, ref defs, code spans, and URLs."""

  block: BlockMaskedDocument
  prose_lines: tuple[str, ...]
  zones: tuple[LineZone, ...]
  code_spans: tuple[CodeSpan, ...]
  link_dests: tuple[LinkDestination, ...]
  masked_token_cols_by_line: Mapping[int, tuple[int, ...]] = _EMPTY_COLS


@dataclasses.dataclass(frozen=True, slots=True)
class MaskedDocument:
  r"""Immutable parsed document with length-preserving masked line views.

  Invariant: `len(source_lines) == len(uncommented_lines) == len(prose_lines)`
  and per-line character lengths match across all three views, so `line_starts`
  maps character offsets identically across all joined views.

  Attributes:
    filename: Logical filename or `'<stdin>'`.
    source_text: Original unmodified document text.
    source_lines: Original lines split with `splitlines()`.
    uncommented_lines: Lines with frontmatter, fences, and HTML comments
      replaced by spaces.
    prose_lines: Lines with inline code spans, link destinations, bare URLs,
      horizontal rules, setext underlines, and table separators replaced by
      spaces.
    prose_text: Cached `'\n'.join(prose_lines)` for multi-rule scanning.
    zones: Per-line structural `LineZone` flags.
    suppressions: Per-line `LineSuppression` directive states.
    code_spans: Extracted inline code or verbatim spans in source order.
    link_dests: Extracted link destinations and bare URLs in source order.
    line_starts: Character offset of each line in `'\n'.join(...)` views.
    spans_by_line: Read-only map from 0-based `line_index` to line code spans.
    syntax: Resolved document syntax (`'markdown'`, `'org'`, `'email'`, or
      `'commit'`).
    masked_token_cols_by_line: Read-only map from 0-based `line_index` to sorted
      0-based column offsets of masked non-display tokens (bare URLs, angle
      autolinks, bare Org links, and Org citations).
    headings: Parsed Markdown or Org section headings in document order. Org
      headings tagged `:noexport:` and their subtrees are omitted even though
      their lines keep `LineZone.HEADING`.
  """

  filename: str
  source_text: str
  source_lines: tuple[str, ...]
  uncommented_lines: tuple[str, ...]
  prose_lines: tuple[str, ...]
  prose_text: str
  zones: tuple[LineZone, ...]
  suppressions: tuple[LineSuppression, ...]
  code_spans: tuple[CodeSpan, ...]
  link_dests: tuple[LinkDestination, ...]
  line_starts: tuple[int, ...]
  spans_by_line: Mapping[int, tuple[CodeSpan, ...]] = _EMPTY_SPANS
  syntax: DocSyntax = 'markdown'
  masked_token_cols_by_line: Mapping[int, tuple[int, ...]] = _EMPTY_COLS
  headings: tuple[Heading, ...] = ()

  def offset_to_line_col(self, offset: int) -> tuple[int, int]:
    """Converts a 0-based offset in joined views to 1-based `(line, col)`."""
    if not self.line_starts:
      return (1, 1)
    slot = bisect.bisect_right(self.line_starts, offset) - 1
    line_index = max(0, min(slot, len(self.line_starts) - 1))
    return (line_index + 1, offset - self.line_starts[line_index] + 1)


@dataclasses.dataclass(frozen=True, slots=True)
class ClFooterSpans:
  """Located trailer and trailing `KEY=value` footer lines in a CL.

  Attributes:
    ignored_indices: 0-based line indices of ignored trailer/comment lines.
    footer_indices: 0-based line indices of trailing `KEY=value` footer lines.
    footer_values: Stripped `KEY=value` strings present in the trailing footer.
  """

  ignored_indices: frozenset[int]
  footer_indices: frozenset[int]
  footer_values: frozenset[str]


@dataclasses.dataclass(frozen=True, slots=True)
class Finding:
  """A single normalized prose lint finding.

  Attributes:
    file: Path or `'<stdin>'` where the finding occurred.
    line: 1-based line number of the finding.
    col: 1-based column number of the finding.
    rule: Stable rule identifier (for example, `'em-dash'` or `'cashpw.Slop'`).
    severity: Normalized severity level (`'error'`, `'warning'`, or `'info'`).
    backend: Producing backend (for example, `'structural'`, `'vale'`, or
      `'harper'`).
    match: Matched text snippet or codepoint representation.
    message: Human-readable explanation of the issue.
    fix: Optional suggested remediation text.
    non_overridable: True if inline disable/keep comments cannot suppress it.
    syntax_error: Internal marker for broken-rendering syntax findings that
      remain at `'error'` severity under `--style-as-info` (excluded from JSON).
  """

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
  syntax_error: bool = dataclasses.field(
      default=False, compare=False, repr=False
  )

  def to_dict(self) -> dict[str, object]:
    """Serializes public JSON v1 finding fields (omitting internal flags)."""
    return {
        'file': self.file,
        'line': self.line,
        'col': self.col,
        'rule': self.rule,
        'severity': self.severity,
        'backend': self.backend,
        'match': self.match,
        'message': self.message,
        'fix': self.fix,
        'non_overridable': self.non_overridable,
    }


def structural_finding(
    doc: MaskedDocument,
    line: int,
    col: int,
    rule: str,
    match: str,
    message: str,
    fix: str = '',
    *,
    severity: Severity = 'error',
    non_overridable: bool = False,
    syntax_error: bool = False,
) -> Finding:
  """Builds a `Finding` emitted by the in-process `'structural'` backend."""
  return Finding(
      file=doc.filename,
      line=line,
      col=col,
      rule=rule,
      severity=severity,
      backend='structural',
      match=match,
      message=message,
      fix=fix,
      non_overridable=non_overridable,
      syntax_error=syntax_error,
  )


@dataclasses.dataclass(frozen=True, slots=True)
class DocumentStats:
  """Aggregate prose and diagnostic statistics across linted inputs.

  Attributes:
    files: Number of linted input documents.
    words: Total eligible body-prose word count (excluding inline code spans).
    code_spans: Total eligible body-prose inline code spans.
    backticks_per_100w: Inline code spans per 100 body-prose words.
    sentences: Total prose sentences counted across inputs.
    sentence_words_p50: Median sentence length in words, counting each inline
      code span as one word (0 when no sentences).
    sentence_words_p90: 90th-percentile sentence length in words, counting each
      inline code span as one word (0 when none).
    errors: Count of reported error findings.
    warnings: Count of reported warning findings.
    info: Count of reported info findings.
  """

  files: int
  words: int
  code_spans: int
  backticks_per_100w: float
  sentences: int
  sentence_words_p50: int
  sentence_words_p90: int
  errors: int
  warnings: int
  info: int


@dataclasses.dataclass(frozen=True, slots=True)
class LintResult:
  """Aggregated lint outcome across one or more inputs.

  Attributes:
    profile: Profile name used for linting.
    backends: Ordered names of backends that ran successfully.
    skipped_backends: Read-only mapping from skipped backend name to reason.
    findings: Deterministically sorted tuple of non-suppressed findings.
    ok: True when no finding exceeds the active failure threshold.
    stats: Optional aggregate prose and diagnostic statistics when requested.
    skipped_backend_details: Read-only mapping from skipped backend name to
      optional human-readable diagnostic detail for stderr output (excluded from
      JSON serialization and equality comparisons).
  """

  profile: ProfileName
  backends: tuple[str, ...]
  skipped_backends: Mapping[str, str]
  findings: tuple[Finding, ...]
  ok: bool
  stats: DocumentStats | None = None
  skipped_backend_details: Mapping[str, str] = dataclasses.field(
      default=_EMPTY_SKIP_DETAILS, compare=False, repr=False
  )


@dataclasses.dataclass(frozen=True, slots=True)
class BackendRunOutcome:
  """Result of running an external backend, preserving failure diagnostics.

  Attributes:
    findings: Normalized findings emitted by the backend.
    skip_reason: Machine-readable skip reason on backend failure, or None on
      success.
    detail: Optional human-readable diagnostic detail (for example, stderr).
  """

  findings: tuple[Finding, ...] = ()
  skip_reason: BackendSkipReason | None = None
  detail: str = ''


@dataclasses.dataclass(frozen=True, slots=True)
class BacktickDensityConfig:
  """Thresholds for body-prose inline code span density checks."""

  enabled: bool = False
  min_words: int = 20
  warn_per_100w: float = 1.0
  error_per_100w: float = 2.0
  max_per_sentence: int = 3


@dataclasses.dataclass(frozen=True, slots=True)
class PatternCountLimit:
  """Compiled threshold capping prose matches of one regex pattern.

  Attributes:
    rule: Stable rule identifier emitted when the count exceeds a threshold.
    regex: Precompiled regular expression scanned against eligible prose.
    warn: Maximum allowed count before emitting a warning, or None.
    error: Maximum allowed count before emitting an error, or None.
    message: Human-readable explanation template accepting `{count}` and
      `{limit}`.
    fix: Optional suggested remediation text.
  """

  rule: str
  regex: re.Pattern[str]
  warn: int | None = None
  error: int | None = None
  message: str = 'Too many matches ({count}; {limit}).'
  fix: str = ''


@dataclasses.dataclass(frozen=True, slots=True)
class ShortProseLimitsConfig:
  """Thresholds for concise short-prose surfaces such as review comments.

  Attributes:
    enabled: Whether short-prose limit checks run on this profile.
    warn_words: Maximum eligible body words before warning, or None.
    error_words: Maximum eligible body words before erroring, or None.
    warn_words_per_sentence: Maximum words in one sentence before warning, or
      None.
    error_words_per_sentence: Maximum words in one sentence before erroring, or
      None.
    warn_sentences: Maximum prose sentences before warning, or None.
    error_sentences: Maximum prose sentences before erroring, or None.
    warn_line_refs: Maximum inline line references before warning, or None.
    error_line_refs: Maximum inline line references before erroring, or None.
    warn_semicolons: Maximum prose semicolons before warning, or None.
    error_semicolons: Maximum prose semicolons before erroring, or None.
    warn_parentheticals: Maximum prose parentheticals before warning, or None.
    error_parentheticals: Maximum prose parentheticals before erroring, or None.
    warn_unique_backticks: Maximum unique inline code spans before warning, or
      None.
    error_unique_backticks: Maximum unique inline code spans before erroring, or
      None.
    warn_backtick_lead: When True, warns if sentence 1 starts with an inline
      code span.
    warn_bare_urls: When True, warns on bare `http://` or `https://` URLs.
    pattern_counts: Optional extra regex match-count limits (for example,
      overlay-configured link caps).
  """

  enabled: bool = False
  warn_words: int | None = None
  error_words: int | None = None
  warn_words_per_sentence: int | None = None
  error_words_per_sentence: int | None = None
  warn_sentences: int | None = None
  error_sentences: int | None = None
  warn_line_refs: int | None = None
  error_line_refs: int | None = None
  warn_semicolons: int | None = None
  error_semicolons: int | None = None
  warn_parentheticals: int | None = None
  error_parentheticals: int | None = None
  warn_unique_backticks: int | None = None
  error_unique_backticks: int | None = None
  warn_backtick_lead: bool = False
  warn_bare_urls: bool = False
  pattern_counts: tuple[PatternCountLimit, ...] = ()


@dataclasses.dataclass(frozen=True, slots=True)
class BoldColonWallConfig:
  """Thresholds for bold-lead bullet wall and bold paragraph checks."""

  enabled: bool = False
  error_consecutive: int = 4
  warn_min_list_items: int = 4
  warn_ratio: float = 0.5
  warn_whole_paragraph: bool = True


@dataclasses.dataclass(frozen=True, slots=True)
class BoldLabelEchoConfig:
  """Settings for bold-colon list label subject-echo checks.

  Attributes:
    enabled: Whether bold-label subject-echo checks run on this profile.
  """

  enabled: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class ListLeadCountConfig:
  """Settings for count-before-list lead-in checks.

  Attributes:
    enabled: Whether count-before-list lead-in checks run on this profile.
  """

  enabled: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class NestedListConfig:
  """Thresholds for nested bullet and ordered list depth checks.

  Attributes:
    enabled: Whether nested list depth checks run on this profile.
    max_depth: Maximum permitted list nesting depth (1-based) before flagging.
  """

  enabled: bool = False
  max_depth: int = 2


class FootnoteMode(str, enum.Enum):
  """Policy for Markdown footnote validation or banning on a profile."""

  DISABLED = 'disabled'
  VALIDATE = 'validate'
  BAN_ALL = 'ban_all'


@dataclasses.dataclass(frozen=True, slots=True)
class FootnoteIntegrityConfig:
  """Settings for Markdown footnote validation or surface-level banning.

  Attributes:
    mode: Footnote enforcement policy (`DISABLED`, `VALIDATE`, or `BAN_ALL`).
  """

  mode: FootnoteMode = FootnoteMode.DISABLED


@dataclasses.dataclass(frozen=True, slots=True)
class DetailsLayerConfig:
  """Settings for `<details>` spacing, `<summary>`, and above-fold caps."""

  enabled: bool = False
  max_backticks_per_paragraph_above_details: int = 1


@dataclasses.dataclass(frozen=True, slots=True)
class ClHygieneConfig:
  """Settings for CL description structural and footer checks."""

  enabled: bool = False
  max_subject_len: int = 72
  banned_headers: frozenset[str] = frozenset()
  require_markdown_tag: str = 'MARKDOWN=true'
  footer_ignore_prefixes: tuple[str, ...] = ()
  required_final_footer_tags: tuple[str, ...] = ()


@dataclasses.dataclass(frozen=True, slots=True)
class AcronymsConfig:
  """Settings for unexpanded-acronym and reverse-definition checks.

  Attributes:
    enabled: Whether acronym expansion checks run on this profile.
    min_count: Minimum occurrences required before flagging an unexpanded
      acronym (default 1 flags single-use unexpanded acronyms too, reported once
      at the first occurrence).
    skip_details: Whether to skip `<details>` fold interiors when checking
      acronyms (enabled on `bug`).
  """

  enabled: bool = False
  min_count: int = 1
  skip_details: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class ProfileConfig:
  """Compiled per-profile structural, Vale, and Harper rule configuration.

  Attributes:
    backtick_density: Body-prose inline code density thresholds.
    short_prose_limits: Concise short-prose count and length thresholds.
    bold_colon_wall: Bold-lead bullet wall and bold paragraph thresholds.
    bold_label_echo: Bold-colon list label subject-echo settings.
    list_lead_count: Count-before-list lead-in settings.
    nested_list: Nested bullet and ordered list depth thresholds.
    footnote_integrity: Footnote validation or banning policy.
    details_layer: `<details>` spacing and above-fold backtick settings.
    cl_hygiene: CL description structural and footer settings.
    acronyms: Unexpanded-acronym and reverse-definition settings.
    vale_disabled_rules: Vale rule IDs disabled in `.vale.ini` for this profile,
      including dotted IDs from `disabled_rules`.
    harper_disabled_rules: Harper rule names disabled via `--ignore` for this
      profile, including `harper.`-prefixed `disabled_rules` entries (with the
      prefix removed).
    disabled_rules: Overridable rule IDs suppressed for this profile (never
      suppresses `non_overridable=True` safety rules). Config parsing copies
      dotted Vale IDs into `vale_disabled_rules` and Harper rules into
      `harper_disabled_rules`; Harper rules need the `harper.` prefix here.
  """

  backtick_density: BacktickDensityConfig = BacktickDensityConfig()
  short_prose_limits: ShortProseLimitsConfig = ShortProseLimitsConfig()
  bold_colon_wall: BoldColonWallConfig = BoldColonWallConfig()
  bold_label_echo: BoldLabelEchoConfig = BoldLabelEchoConfig()
  list_lead_count: ListLeadCountConfig = ListLeadCountConfig()
  nested_list: NestedListConfig = NestedListConfig()
  footnote_integrity: FootnoteIntegrityConfig = FootnoteIntegrityConfig()
  details_layer: DetailsLayerConfig = DetailsLayerConfig()
  cl_hygiene: ClHygieneConfig = ClHygieneConfig()
  acronyms: AcronymsConfig = AcronymsConfig()
  vale_disabled_rules: tuple[str, ...] = ()
  harper_disabled_rules: tuple[str, ...] = ()
  disabled_rules: tuple[str, ...] = ()


@dataclasses.dataclass(frozen=True, slots=True)
class CompiledPatternRule:
  """A validated, precompiled data-driven regex rule.

  Attributes:
    rule: Stable rule identifier emitted on findings.
    regex: Precompiled regular expression pattern.
    message: Human-readable explanation of the violation.
    fix: Optional suggested remediation text.
    severity: Normalized severity level.
    non_overridable: True if inline disable/keep comments cannot suppress it.
    scope: Document view scanned by this rule.
    profiles: Profiles where the rule runs, or None to match all profiles.
    syntax_error: True if broken-rendering syntax findings should remain at
      `'error'` severity under `--style-as-info`.
  """

  rule: str
  regex: re.Pattern[str]
  message: str
  fix: str
  severity: Severity
  non_overridable: bool
  scope: PatternScope
  profiles: frozenset[ProfileName] | None
  syntax_error: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class CompiledBacktickRule:
  """A validated, precompiled rule flagging backticked plain-prose tokens.

  Attributes:
    regex: Precompiled full-match regular expression for span content.
    message: Human-readable explanation of the violation.
    fix: Optional suggested remediation text.
    severity: Normalized severity level.
    non_overridable: True if inline disable/keep comments cannot suppress it.
    profiles: Profiles where the rule runs, or None to match all profiles.
  """

  regex: re.Pattern[str]
  message: str
  fix: str
  severity: Severity
  non_overridable: bool
  profiles: frozenset[ProfileName] | None


@dataclasses.dataclass(frozen=True, slots=True)
class ShortlinkCollisionConfig:
  """Precompiled shortlink prefix collision rule settings."""

  regex: re.Pattern[str]
  profiles: frozenset[ProfileName]
  severity: Severity
  non_overridable: bool


@dataclasses.dataclass(frozen=True, slots=True)
class CompiledConfig:
  """Immutable, validated configuration compiled from base and overlay JSON.

  Attributes:
    version: Schema version string from configuration JSON.
    profiles: Read-only mapping from profile name to `ProfileConfig`.
    safety_patterns: Precompiled safety pattern rules.
    dismissive_triage_patterns: Precompiled dismissive-triage pattern rules.
    backticked_prose_patterns: Precompiled backticked-prose token rules.
    shortlink_collisions: Precompiled shortlink collision settings, or None when
      no collision prefixes are configured.
    base_dir: Base directory containing `profiles.json` when loaded from disk,
      or empty string for in-memory parsed configs.
    overlay_dir: Resolved overlay directory path when loaded from disk, or None
      when no overlay directory is active.
    known_acronyms: Uppercase acronyms accepted without expansion from base
      config, overlay config, and overlay Vale `accept.txt` vocabularies.
    vale_bin_names: Ordered fallback executable names searched after `'vale'`
      when locating a Vale binary.
    harper_dialect: Harper English dialect passed via `--dialect`.
    harper_disabled_rules: Top-level Harper rule names disabled across all
      profiles via `--ignore`.
    harper_bin_names: Ordered fallback executable names searched after
      `'harper-cli'` when locating a Harper binary.
    harper_mask_patterns: Precompiled regexes masked to same-length inline code
      spans before passing prose to Harper.
  """

  version: str
  profiles: Mapping[ProfileName, ProfileConfig]
  safety_patterns: tuple[CompiledPatternRule, ...]
  dismissive_triage_patterns: tuple[CompiledPatternRule, ...]
  backticked_prose_patterns: tuple[CompiledBacktickRule, ...]
  shortlink_collisions: ShortlinkCollisionConfig | None
  base_dir: str = ''
  overlay_dir: str | None = None
  known_acronyms: frozenset[str] = frozenset()
  vale_bin_names: tuple[str, ...] = ()
  harper_dialect: str = 'American'
  harper_disabled_rules: tuple[str, ...] = ()
  harper_bin_names: tuple[str, ...] = ()
  harper_mask_patterns: tuple[re.Pattern[str], ...] = ()


def coerce_str_tuple(value: object, field_name: str) -> tuple[str, ...]:
  """Returns `value` as a tuple of strings, rejecting bare `str` or `bytes`.

  Args:
    value: Tuple or list of strings to normalize.
    field_name: Option name used in error messages.

  Returns:
    `value` as a tuple, so frozen option bundles stay hashable.

  Raises:
    ValueError: If `value` is a bare `str` or `bytes`, is not a tuple or list,
      or holds non-string items.
  """
  if isinstance(value, (str, bytes)):
    raise ValueError(
        f'{field_name} must be a sequence of strings, not a bare '
        f'{type(value).__name__}.'
    )
  if not isinstance(value, (tuple, list)):
    raise ValueError(
        f'{field_name} must be a tuple or list of strings, got '
        f'{type(value).__name__}.'
    )
  for item in value:
    if not isinstance(item, str):
      raise ValueError(
          f'{field_name} items must be strings, got {type(item).__name__}.'
      )
  return tuple(value)


@dataclasses.dataclass(frozen=True, slots=True, kw_only=True)
class LintOptions:
  """Immutable configuration options controlling one `lint_prose` run.

  `lint_text` and `lint_files` use these defaults for any option omitted from
  both `options=` and their individual keyword arguments.

  Attributes:
    profile: Profile name defined in the active config (default: `'human-doc'`).
    syntax: Syntax parser (`'auto'`, `'markdown'`, `'org'`, `'email'`, or
      `'commit'`).
    strict: When True, warnings also cause `LintResult.ok` to be False.
    safety_only: When True, skips Vale, Harper, and non-safety checks (still
      enforces non-overridable `'cl-required-footer'` on profiles with
      `cl_hygiene.enabled` unless `require_footers=False`).
    require_footers: When False, skips required final footer tag checks on
      profiles with `cl_hygiene.enabled`.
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
    disabled_rules: Tuple of rule IDs (or comma-separated strings) to suppress;
      ignored for non-overridable safety rules. Lists are coerced to tuples and
      a bare string is rejected.
    glossary_terms: Tuple of glossary file paths or comma-separated inline
      terms, set by the `glossary=` keyword of `lint_text` and `lint_files`.
      Lists are coerced to tuples and a bare string is rejected.
    use_user_glossary: When True with `safety_only=False`, auto-loads
      `~/.config/lint_prose/glossary.txt` (or `LINT_PROSE_GLOSSARY_PATH`) for
      Vale, Harper, and acronym checks, and merges
      `~/.config/harper-ls/dictionary.txt` into Harper runs only.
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
  vale_timeout_s: float = DEFAULT_VALE_TIMEOUT_S
  harper_bin: str | None = None
  harper_timeout_s: float = DEFAULT_HARPER_TIMEOUT_S
  config: CompiledConfig | None = None
  style_as_info: bool = False
  baseline: int | None = None
  disabled_rules: tuple[str, ...] = ()
  glossary_terms: tuple[str, ...] = ()
  use_user_glossary: bool = True
  include_stats: bool = False

  def __post_init__(self) -> None:
    # Frozen dataclasses need object.__setattr__ to normalize fields.
    object.__setattr__(
        self,
        'disabled_rules',
        coerce_str_tuple(self.disabled_rules, 'disabled_rules'),
    )
    object.__setattr__(
        self,
        'glossary_terms',
        coerce_str_tuple(self.glossary_terms, 'glossary_terms'),
    )
