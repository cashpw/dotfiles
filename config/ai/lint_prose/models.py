"""Core immutable data models, zone flags, and configuration types."""

import bisect
from collections.abc import Mapping
import dataclasses
import enum
import re
import types
from typing import Literal

SCHEMA_VERSION = '1'
SUPPORTED_PROFILES: frozenset[str] = frozenset({'human-doc', 'cl-desc', 'bug'})
DEFAULT_VALE_TIMEOUT_S = 5.0

Severity = Literal['error', 'warning', 'info']
Backend = Literal['structural', 'vale']
ProfileName = Literal['human-doc', 'cl-desc', 'bug']
JsonObject = Mapping[str, object]


class LineZone(enum.IntFlag):
  """Per-line Markdown structural zone bitmask (excludes directives)."""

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


CODE_OR_FRONTMATTER = LineZone.FRONTMATTER | LineZone.FENCE
NON_PROSE = (
    CODE_OR_FRONTMATTER | LineZone.HORIZONTAL_RULE | LineZone.SETEXT_UNDERLINE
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
  """Inline directive suppression state active on one source line.

  Attributes:
    disabled_rules: Lowercased rule IDs disabled on this line (`'*'` for all).
    vale_off: True when a `<!-- vale off -->` block covers this line.
  """

  disabled_rules: frozenset[str] = frozenset()
  vale_off: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class CodeSpan:
  """An inline Markdown backtick code span.

  Attributes:
    line: 1-based line number of the opening backtick.
    col: 1-based column of the opening backtick.
    content: Inner text between the opening and closing backtick runs.
  """

  line: int
  col: int
  content: str


_EMPTY_SPANS: Mapping[int, tuple[CodeSpan, ...]] = types.MappingProxyType({})


@dataclasses.dataclass(frozen=True, slots=True)
class LinkDestination:
  """A parsed Markdown link destination or bare URL.

  Attributes:
    url: Extracted URL or destination string.
    line: 1-based line number of the destination.
    col: 1-based starting column of the destination.
    is_markdown_link: True for inline `[text](url)` Markdown syntax.
  """

  url: str
  line: int
  col: int
  is_markdown_link: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class SourceDocument:
  r"""Stage 1 masker input containing split lines and line-start offsets.

  Attributes:
    filename: Logical filename or `'<stdin>'`.
    source_text: Original unmodified document text.
    source_lines: Original lines split with `splitlines()`.
    line_starts: Character offset of each line in `'\n'.join(source_lines)`.
  """

  filename: str
  source_text: str
  source_lines: tuple[str, ...]
  line_starts: tuple[int, ...]


@dataclasses.dataclass(frozen=True, slots=True)
class BlockMaskedDocument:
  """Stage 2 masker output after frontmatter, fences, and HTML comments.

  Attributes:
    source: Stage 1 source document.
    uncommented_lines: Lines with frontmatter, fences, and HTML comments
      replaced by spaces while preserving per-line character lengths.
    zones: Per-line structural zones populated so far.
    suppressions: Per-line inline directive suppression states.
  """

  source: SourceDocument
  uncommented_lines: tuple[str, ...]
  zones: tuple[LineZone, ...]
  suppressions: tuple[LineSuppression, ...]


@dataclasses.dataclass(frozen=True, slots=True)
class InlineMaskedDocument:
  """Stage 3 masker output after tables, reference defs, code spans, and URLs.

  Attributes:
    block: Stage 2 block-masked document.
    prose_lines: Lines with inline code spans, link destinations, bare URLs,
      horizontal rules, setext underlines, and table separators masked to spaces
      while preserving per-line character lengths.
    zones: Per-line structural zones including HR, setext, and table flags.
    code_spans: Extracted inline backtick code spans in source order.
    link_dests: Extracted link destinations and bare URLs in source order.
  """

  block: BlockMaskedDocument
  prose_lines: tuple[str, ...]
  zones: tuple[LineZone, ...]
  code_spans: tuple[CodeSpan, ...]
  link_dests: tuple[LinkDestination, ...]


@dataclasses.dataclass(frozen=True, slots=True)
class MaskedDocument:
  r"""Immutable parsed document with length-preserving masked line views.

  Invariant: `len(source_lines) == len(uncommented_lines) == len(prose_lines)`
  and for every `line_index`, `len(source_lines[line_index]) ==
  len(uncommented_lines[line_index]) == len(prose_lines[line_index])`, so
  `line_starts` maps character offsets identically across all joined views.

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
    code_spans: Extracted inline backtick code spans in source order.
    link_dests: Extracted link destinations and bare URLs in source order.
    line_starts: Character offset of each line in `'\n'.join(...)` views.
    spans_by_line: Read-only map from 0-based `line_index` to code spans on that
      line.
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

  def offset_to_line_col(self, offset: int) -> tuple[int, int]:
    r"""Converts a 0-based character offset to 1-based `(line, col)`.

    Args:
      offset: 0-based character offset in a `'\n'.join(...)` line view.

    Returns:
      1-based `(line_number, column)` pair; returns `(1, 1)` for empty docs.
    """
    if not self.line_starts:
      return (1, 1)
    line_index = max(
        0,
        min(
            bisect.bisect_right(self.line_starts, offset) - 1,
            len(self.line_starts) - 1,
        ),
    )
    return (line_index + 1, offset - self.line_starts[line_index] + 1)


@dataclasses.dataclass(frozen=True, slots=True)
class ClFooterSpans:
  """Located trailer and final footer-tag line indices in a CL description.

  Attributes:
    ignored_indices: 0-based line indices of ignored trailer blocks.
    footer_indices: 0-based line indices of the trailing `KEY=value` block.
    footer_values: Stripped lines present in the trailing footer block.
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
    backend: Producing backend (`'structural'` or `'vale'`).
    match: Matched text snippet or codepoint representation.
    message: Human-readable explanation of the issue.
    fix: Optional suggested remediation text.
    non_overridable: True if inline disable/keep comments cannot suppress it.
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


@dataclasses.dataclass(frozen=True, slots=True)
class LintResult:
  """Aggregated lint outcome across one or more inputs.

  Attributes:
    profile: Profile name used for linting.
    backends: Ordered names of backends that ran successfully.
    skipped_backends: Read-only mapping from skipped backend name to reason.
    findings: Deterministically sorted tuple of non-suppressed findings.
    ok: True when no finding exceeds the active failure threshold.
  """

  profile: ProfileName
  backends: tuple[str, ...]
  skipped_backends: Mapping[str, str]
  findings: tuple[Finding, ...]
  ok: bool


@dataclasses.dataclass(frozen=True, slots=True)
class ValeRunOutcome:
  """Result of running Vale on one document, preserving failure diagnostics.

  Attributes:
    findings: Parsed Vale findings, or empty on failure/skip.
    skip_reason: Stable skip/error token, or None when Vale succeeded.
    detail: Optional stderr or exception detail for diagnostics.
  """

  findings: tuple[Finding, ...] = ()
  skip_reason: str | None = None
  detail: str = ''


@dataclasses.dataclass(frozen=True, slots=True)
class BacktickDensityConfig:
  """Thresholds for body-prose inline code span density checks.

  Attributes:
    enabled: Whether the check runs for this profile.
    min_words: Minimum eligible prose word count before checking document rate.
    warn_per_100w: Warning threshold in spans per 100 prose words.
    error_per_100w: Error threshold in spans per 100 prose words.
    max_per_sentence: Minimum spans in one sentence that triggers a warning.
  """

  enabled: bool = False
  min_words: int = 20
  warn_per_100w: float = 1.0
  error_per_100w: float = 2.0
  max_per_sentence: int = 3


@dataclasses.dataclass(frozen=True, slots=True)
class BoldColonWallConfig:
  """Thresholds for bold-lead bullet wall and whole-paragraph bold checks.

  Attributes:
    enabled: Whether the check runs for this profile.
    error_consecutive: Consecutive bold-colon items that trigger an error.
    warn_min_list_items: Minimum list length for ratio-based warning checks.
    warn_ratio: Fraction of bold-colon items above which a warning fires.
    warn_whole_paragraph: Whether to warn when an entire paragraph is bolded.
  """

  enabled: bool = False
  error_consecutive: int = 4
  warn_min_list_items: int = 4
  warn_ratio: float = 0.5
  warn_whole_paragraph: bool = True


@dataclasses.dataclass(frozen=True, slots=True)
class FootnoteIntegrityConfig:
  """Settings for Markdown footnote validation or surface-level banning.

  Attributes:
    enabled: Whether the check runs for this profile.
    ban_all: True to forbid all footnote references and definitions.
  """

  enabled: bool = False
  ban_all: bool = False


@dataclasses.dataclass(frozen=True, slots=True)
class DetailsLayerConfig:
  """Settings for `<details>` spacing, `<summary>`, and above-fold caps.

  Attributes:
    enabled: Whether the check runs for this profile.
    max_backticks_per_paragraph_above_details: Maximum inline code spans allowed
      in a single prose paragraph above `<details>`.
  """

  enabled: bool = False
  max_backticks_per_paragraph_above_details: int = 1


@dataclasses.dataclass(frozen=True, slots=True)
class ClHygieneConfig:
  """Settings for CL description structural and footer checks.

  Attributes:
    enabled: Whether CL hygiene checks run for this profile.
    max_subject_len: Maximum recommended character length for line 1.
    banned_headers: Lowercased boilerplate header titles forbidden in bodies.
    require_markdown_tag: Footer tag required when Markdown syntax is present.
    footer_ignore_prefixes: Trailer line prefixes ignored in footer scanning.
    required_final_footer_tags: Tags required in the final footer block.
  """

  enabled: bool = False
  max_subject_len: int = 72
  banned_headers: frozenset[str] = frozenset()
  require_markdown_tag: str = 'MARKDOWN=true'
  footer_ignore_prefixes: tuple[str, ...] = ()
  required_final_footer_tags: tuple[str, ...] = ()


@dataclasses.dataclass(frozen=True, slots=True)
class ProfileConfig:
  """Compiled per-profile structural and Vale rule configuration.

  Attributes:
    backtick_density: Backtick density thresholds.
    bold_colon_wall: Bold-colon wall thresholds.
    footnote_integrity: Footnote validation or ban settings.
    details_layer: Details/summary layout and above-fold settings.
    cl_hygiene: CL description structural and footer settings.
    vale_disabled_rules: Deduplicated Vale rule IDs disabled for this profile.
  """

  backtick_density: BacktickDensityConfig = dataclasses.field(
      default_factory=BacktickDensityConfig
  )
  bold_colon_wall: BoldColonWallConfig = dataclasses.field(
      default_factory=BoldColonWallConfig
  )
  footnote_integrity: FootnoteIntegrityConfig = dataclasses.field(
      default_factory=FootnoteIntegrityConfig
  )
  details_layer: DetailsLayerConfig = dataclasses.field(
      default_factory=DetailsLayerConfig
  )
  cl_hygiene: ClHygieneConfig = dataclasses.field(
      default_factory=ClHygieneConfig
  )
  vale_disabled_rules: tuple[str, ...] = ()


@dataclasses.dataclass(frozen=True, slots=True)
class CompiledPatternRule:
  """A validated, precompiled data-driven regex rule.

  Attributes:
    rule: Finding rule identifier.
    regex: Precompiled regular expression pattern.
    message: Human-readable diagnostic message.
    fix: Suggested remediation text.
    severity: Normalized finding severity.
    non_overridable: True if inline suppression comments cannot mute it.
    scope: Validated document scope scanned by this rule.
    profiles: Target profiles, or None when active across all profiles.
  """

  rule: str
  regex: re.Pattern[str]
  message: str
  fix: str
  severity: Severity
  non_overridable: bool
  scope: PatternScope
  profiles: frozenset[ProfileName] | None


@dataclasses.dataclass(frozen=True, slots=True)
class CompiledBacktickRule:
  """A validated, precompiled rule flagging backticked plain-prose tokens.

  Attributes:
    regex: Precompiled fullmatch pattern for stripped code-span content.
    message: Human-readable diagnostic message.
    fix: Suggested remediation text.
    severity: Normalized finding severity.
    non_overridable: True if inline suppression comments cannot mute it.
    profiles: Target profiles, or None when active across all profiles.
  """

  regex: re.Pattern[str]
  message: str
  fix: str
  severity: Severity
  non_overridable: bool
  profiles: frozenset[ProfileName] | None


@dataclasses.dataclass(frozen=True, slots=True)
class ShortlinkCollisionConfig:
  """Precompiled shortlink prefix collision rule settings.

  Attributes:
    regex: Precompiled pattern matching unbackticked colliding paths.
    profiles: Profiles where collision checking is active.
    severity: Normalized finding severity.
    non_overridable: True if inline suppression comments cannot mute it.
  """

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
    footer_ignore_prefixes: Top-level deduplicated ignored trailer prefixes.
    required_final_footer_tags: Top-level deduplicated required footer tags.
    base_dir: Base directory containing `profiles.json` when loaded from disk,
      or empty string for in-memory parsed configs.
    overlay_dir: Resolved overlay directory path when loaded from disk, or None
      when no overlay directory is active.
  """

  version: str
  profiles: Mapping[ProfileName, ProfileConfig]
  safety_patterns: tuple[CompiledPatternRule, ...]
  dismissive_triage_patterns: tuple[CompiledPatternRule, ...]
  backticked_prose_patterns: tuple[CompiledBacktickRule, ...]
  shortlink_collisions: ShortlinkCollisionConfig | None
  footer_ignore_prefixes: tuple[str, ...]
  required_final_footer_tags: tuple[str, ...]
  base_dir: str = ''
  overlay_dir: str | None = None
