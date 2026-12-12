"""Shared pure prose IR: body paragraphs, sentences, code spans, and stats."""

import bisect
from collections.abc import Iterator, Sequence, Set
import dataclasses
import math
import re

from . import mask_blocks
from . import models

DENSITY_SKIP_ZONES = (
    models.NON_PROSE
    | models.LineZone.TABLE
    | models.LineZone.FOOTNOTE
    | models.LineZone.APPENDIX
    | models.LineZone.FOR_AGENTS
    | models.LineZone.TOP_METADATA
    | models.LineZone.DETAILS
)
_STRUCTURAL_NON_BODY = (
    models.NON_PROSE
    | models.LineZone.HEADING
    | models.LineZone.LIST_ITEM
    | models.LineZone.TABLE
)
DEFAULT_BODY_SKIP_ZONES = (
    _STRUCTURAL_NON_BODY
    | models.LineZone.FOOTNOTE
    | models.LineZone.TOP_METADATA
)

_SENTENCE_SPLIT_RE = re.compile(r'([.!?]+)(["\')\]]*)(?:\s+|$)')
_ABBREV_END_RE = re.compile(
    r'(?:^|[\s(])(?:e\.g|i\.e|vs|etc|cf|al|Dr|Mr|Mrs|Ms|Prof|Inc|Ltd|Jr|Sr|'
    r'St)\.$',
    re.IGNORECASE,
)


@dataclasses.dataclass(frozen=True, slots=True)
class ProseSentence:
  """One segmented prose sentence with attached inline code spans.

  Attributes:
    line: 1-based starting line number of the sentence in the document.
    col: 1-based starting column number of the sentence on `line`.
    prose_text: Joined masked prose text of the sentence, stripped of leading
      and trailing whitespace.
    code_spans: Inline `CodeSpan` objects occurring within this sentence in
      source order.
    word_count: Total word count of the sentence, counting each inline code span
      as one word.
  """

  line: int
  col: int
  prose_text: str
  code_spans: tuple[models.CodeSpan, ...]
  word_count: int


@dataclasses.dataclass(frozen=True, slots=True)
class DocProseMetrics:
  """Per-document prose metrics used to aggregate `DocumentStats`.

  Attributes:
    words: Prose word count (excluding inline code spans) over every line
      outside `DENSITY_SKIP_ZONES`, including headings and list items.
    code_spans: Inline code span count over the same lines as `words`.
    sentence_word_counts: Word count per sentence (counting each inline code
      span as one word) over `iter_body_paragraphs` only, so headings and list
      items never contribute sentences.
  """

  words: int
  code_spans: int
  sentence_word_counts: tuple[int, ...]


def iter_prose_blocks(
    doc: models.MaskedDocument,
    *,
    skip_zones: models.LineZone,
    eligible_lines: Set[int] | None = None,
) -> Iterator[tuple[int, ...]]:
  """Yields contiguous eligible prose line-index tuples across prose blocks.

  Unlike `iter_body_paragraphs`, this yields heading and list-item blocks unless
  `LineZone.HEADING` or `LineZone.LIST_ITEM` are included in `skip_zones`.
  Headings and Org `#+` keyword lines (such as `#+TITLE:` or `#+CAPTION:`)
  always form single-line blocks so adjacent lines never merge into one
  sentence.

  Args:
    doc: Masked document to segment into prose blocks.
    skip_zones: Bitmask of `LineZone` flags that break or exclude lines.
    eligible_lines: Optional set of allowed 0-based line indices, or None to
      treat all non-skipped, non-boundary lines as eligible.

  Yields:
    Tuples of 0-based line indices forming each contiguous prose block.
  """
  is_org = doc.syntax == 'org'
  current: list[int] = []
  for line_index, line in enumerate(doc.uncommented_lines):
    zone = doc.zones[line_index]
    is_boundary = (
        not line.strip()
        or bool(zone & skip_zones)
        or (eligible_lines is not None and line_index not in eligible_lines)
        or (
            not is_org
            and (
                bool(mask_blocks.HTML_BLOCK_TAG_RE.match(line))
                or bool(mask_blocks.LINK_DEF_RE.match(line))
            )
        )
    )
    if is_boundary:
      if current:
        yield tuple(current)
        current = []
      continue
    if zone & models.LineZone.HEADING or (
        is_org and line.lstrip().startswith('#+')
    ):
      if current:
        yield tuple(current)
        current = []
      yield (line_index,)
      continue
    block_start = (
        mask_blocks.starts_org_block(line)
        if is_org
        else mask_blocks.starts_block(line)
    )
    if current and block_start:
      yield tuple(current)
      current = []
    current.append(line_index)
  if current:
    yield tuple(current)


def iter_body_paragraphs(
    doc: models.MaskedDocument,
    *,
    skip_zones: models.LineZone = DEFAULT_BODY_SKIP_ZONES,
    eligible_lines: Set[int] | None = None,
) -> Iterator[tuple[int, ...]]:
  """Yields contiguous 0-based line-index tuples for true body-prose paragraphs.

  Always excludes headings (`HEADING`), list items and their continuations
  (`LIST_ITEM`), tables (`TABLE`), `NON_PROSE` zones, Markdown blockquotes,
  HTML `<details>`/`<summary>` tags, Markdown reference link definitions, and
  Org `#+` keyword lines, in addition to any zones in `skip_zones`.

  Args:
    doc: Masked document to segment into body-prose paragraphs.
    skip_zones: Bitmask of additional `LineZone` flags to skip (defaults to
      `DEFAULT_BODY_SKIP_ZONES`).
    eligible_lines: Optional set of allowed 0-based line indices, or None to
      treat all non-skipped body-prose lines as eligible.

  Yields:
    Tuples of 0-based line indices forming each body-prose paragraph.
  """
  effective_skip = _STRUCTURAL_NON_BODY | skip_zones
  is_org = doc.syntax == 'org'
  current: list[int] = []
  for line_index, line in enumerate(doc.uncommented_lines):
    stripped = line.strip()
    is_boundary = (
        not stripped
        or bool(doc.zones[line_index] & effective_skip)
        or (eligible_lines is not None and line_index not in eligible_lines)
        or (is_org and stripped.startswith('#+'))
        or (
            not is_org
            and (
                stripped.startswith('>')
                or bool(mask_blocks.HTML_BLOCK_TAG_RE.match(line))
                or bool(mask_blocks.LINK_DEF_RE.match(line))
            )
        )
    )
    if is_boundary:
      if current:
        yield tuple(current)
        current = []
      continue
    current.append(line_index)
  if current:
    yield tuple(current)


def _split_sentence_spans(text: str) -> list[tuple[int, int]]:
  """Splits joined prose text into half-open sentence character spans.

  Each span ends immediately after its terminal punctuation (and any attached
  closing quote or bracket) rather than consuming trailing whitespace, so an
  inline code span that starts the next sentence (masked to spaces in `text`)
  attaches to the following sentence instead of the preceding one.

  Args:
    text: Joined masked prose text for a single paragraph or block.

  Returns:
    Ordered list of `(start, end)` half-open character spans in `text`.
  """
  spans: list[tuple[int, int]] = []
  last_end = 0
  for match in _SENTENCE_SPLIT_RE.finditer(text):
    if match.group(1) == '.' and _ABBREV_END_RE.search(
        text[last_end : match.end(1)]
    ):
      continue
    split_pos = match.end(2)
    spans.append((last_end, split_pos))
    last_end = split_pos
  if last_end < len(text):
    spans.append((last_end, len(text)))
  return spans


def _join_paragraph_with_offsets(
    doc: models.MaskedDocument, paragraph_indices: Sequence[int]
) -> tuple[
    str,
    list[tuple[int, int]],
    list[tuple[int, models.CodeSpan]],
]:
  """Joins paragraph prose lines with per-line offsets and positioned spans."""
  line_segments: list[tuple[int, int]] = []
  positioned_spans: list[tuple[int, models.CodeSpan]] = []
  prose_parts: list[str] = []
  offset = 0
  for line_index in paragraph_indices:
    line_segments.append((offset, line_index))
    for span in doc.spans_by_line.get(line_index, ()):
      positioned_spans.append((offset + span.col - 1, span))
    prose_line = doc.prose_lines[line_index]
    prose_parts.append(prose_line)
    offset += len(prose_line) + 1
  return (' '.join(prose_parts), line_segments, positioned_spans)


def _offset_to_doc_line_col(
    offset: int,
    seg_starts: Sequence[int],
    line_segments: Sequence[tuple[int, int]],
) -> tuple[int, int]:
  """Maps a 0-based joined-paragraph offset to 1-based `(line, col)`."""
  slot = bisect.bisect_right(seg_starts, offset) - 1
  seg_start, line_index = line_segments[
      max(0, min(slot, len(line_segments) - 1))
  ]
  return (line_index + 1, max(1, offset - seg_start + 1))


def iter_sentences(
    doc: models.MaskedDocument, paragraph_indices: Sequence[int]
) -> Iterator[ProseSentence]:
  """Yields engineering-safe `ProseSentence` objects for one paragraph block.

  Attaches every inline `CodeSpan` from `doc.spans_by_line` whose joined offset
  falls within each sentence span, and skips whitespace-only trailing fragments.

  Args:
    doc: Masked document containing `prose_lines` and `spans_by_line`.
    paragraph_indices: Ordered 0-based line indices of one paragraph or block.

  Yields:
    `ProseSentence` instances in document order with `word_count >= 1`.
  """
  if not paragraph_indices:
    return
  joined, line_segments, positioned_spans = _join_paragraph_with_offsets(
      doc, paragraph_indices
  )
  seg_starts = [seg_start for seg_start, _ in line_segments]
  span_cursor = 0
  span_count = len(positioned_spans)

  for sent_start, sent_end in _split_sentence_spans(joined):
    while (
        span_cursor < span_count
        and positioned_spans[span_cursor][0] < sent_start
    ):
      span_cursor += 1
    sent_spans: list[tuple[int, models.CodeSpan]] = []
    scan = span_cursor
    while scan < span_count and positioned_spans[scan][0] < sent_end:
      sent_spans.append(positioned_spans[scan])
      scan += 1
    span_cursor = scan

    raw_slice = joined[sent_start:sent_end]
    prose_words = len(mask_blocks.WORD_RE.findall(raw_slice))
    word_count = prose_words + len(sent_spans)
    if word_count == 0:
      continue

    stripped_left = raw_slice.lstrip()
    if stripped_left:
      prose_start = sent_start + (len(raw_slice) - len(stripped_left))
    else:
      prose_start = sent_end
    code_start = sent_spans[0][0] if sent_spans else sent_end
    start_offset = min(prose_start, code_start)
    line_number, column = _offset_to_doc_line_col(
        start_offset, seg_starts, line_segments
    )
    yield ProseSentence(
        line=line_number,
        col=column,
        prose_text=stripped_left.rstrip(),
        code_spans=tuple(span for _, span in sent_spans),
        word_count=word_count,
    )


def compute_doc_prose_metrics(doc: models.MaskedDocument) -> DocProseMetrics:
  """Computes prose word, code-span, and body sentence-length metrics.

  Args:
    doc: Masked document to measure.

  Returns:
    `DocProseMetrics` whose `words` and `code_spans` cover every line outside
    `DENSITY_SKIP_ZONES` and whose `sentence_word_counts` cover body-prose
    paragraphs only.
  """
  total_words = 0
  total_spans = 0
  for line_index, zone in enumerate(doc.zones):
    if zone & DENSITY_SKIP_ZONES:
      continue
    total_words += len(mask_blocks.WORD_RE.findall(doc.prose_lines[line_index]))
    total_spans += len(doc.spans_by_line.get(line_index, ()))

  sentence_counts: list[int] = []
  for paragraph in iter_body_paragraphs(doc, skip_zones=DENSITY_SKIP_ZONES):
    for sentence in iter_sentences(doc, paragraph):
      sentence_counts.append(sentence.word_count)
  return DocProseMetrics(
      words=total_words,
      code_spans=total_spans,
      sentence_word_counts=tuple(sentence_counts),
  )


def _nearest_rank_percentile(
    sorted_values: Sequence[int], percentile: float
) -> int:
  """Returns the nearest-rank `percentile` value from `sorted_values`, or 0."""
  if not sorted_values:
    return 0
  index = max(
      0,
      min(
          math.ceil(percentile * len(sorted_values)) - 1,
          len(sorted_values) - 1,
      ),
  )
  return sorted_values[index]


def summarize_stats(
    per_doc_metrics: Sequence[DocProseMetrics],
    findings: Sequence[models.Finding],
) -> models.DocumentStats:
  """Aggregates per-document prose metrics and final finding counts."""
  total_words = sum(metric.words for metric in per_doc_metrics)
  total_spans = sum(metric.code_spans for metric in per_doc_metrics)
  all_sentences: list[int] = []
  for metric in per_doc_metrics:
    all_sentences.extend(metric.sentence_word_counts)
  all_sentences.sort()

  errors = sum(1 for finding in findings if finding.severity == 'error')
  warnings = sum(1 for finding in findings if finding.severity == 'warning')
  info = sum(1 for finding in findings if finding.severity == 'info')
  rate = round((total_spans / total_words) * 100.0, 2) if total_words else 0.0
  return models.DocumentStats(
      files=len(per_doc_metrics),
      words=total_words,
      code_spans=total_spans,
      backticks_per_100w=rate,
      sentences=len(all_sentences),
      sentence_words_p50=_nearest_rank_percentile(all_sentences, 0.50),
      sentence_words_p90=_nearest_rank_percentile(all_sentences, 0.90),
      errors=errors,
      warnings=warnings,
      info=info,
  )
