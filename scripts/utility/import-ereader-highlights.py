#!/usr/bin/env python3
"""E-reader highlight importer for Org-mode, org-roam, and org-noter.

Stdlib-only utility that parses e-reader highlights (currently Kindle
`My Clippings.txt`, with a decoupled source protocol for adding KOReader
`.sdr/metadata.*.lua` or Highlight Export adapters), matches highlights to
an attached EPUB/PDF, merges highlights split across page boundaries, restores
paragraph/list formatting from the EPUB XHTML DOM, and writes a full
`org-noter-create-skeleton`-style TOC outline with verified `:NOTER_PAGE:`
offsets (accounting for `nov.el`'s TOC-at-index-0 layout).
"""

from __future__ import annotations

import argparse
from collections.abc import Mapping, Sequence
import dataclasses
import datetime as dt
from html.parser import HTMLParser
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from typing import Optional, Protocol
from urllib.parse import unquote
import uuid
import xml.etree.ElementTree as ET
import zipfile

# Org-mode typography normalization:
# - Em-dash (\u2014) -> --- (Org-mode em-dash)
# - En-dash (\u2013) -> --  (Org-mode en-dash)
# - Smart quotes / ellipsis / invisible chars -> ASCII equivalents
SMART_TRANSLATIONS: Mapping[int, str] = str.maketrans({
    "\u2018": "'",
    "\u2019": "'",
    "\u201c": '"',
    "\u201d": '"',
    "\u2014": "---",
    "\u2013": "--",
    "\u2026": "...",
    "\u00a0": " ",
    "\ufeff": "",
    "\u200b": "",
})

META_RE = re.compile(
    r"^-\s+Your\s+(Highlight|Note|Bookmark)\s+(?:on|at)\s+(.*?)\s*\|\s*Added on\s+(.+)$"
)
PAGE_RE = re.compile(r"page\s+(\d+)(?:-(\d+))?", re.IGNORECASE)
LOC_RE = re.compile(r"Location\s+(\d+)(?:-(\d+))?", re.IGNORECASE)

BLOCK_TAGS: frozenset[str] = frozenset({
    "p", "div", "blockquote", "h1", "h2", "h3", "h4", "h5", "h6",
    "section", "article", "header", "footer", "pre", "tr", "dt", "dd",
    "figure", "figcaption",
})
SKIP_TAGS: frozenset[str] = frozenset({"script", "style", "head", "title", "svg"})


def clean_ascii(text: str) -> str:
    """Normalize smart punctuation and invisible characters to Org-friendly ASCII."""
    return text.translate(SMART_TRANSLATIONS)


def normalize_alnum(text: str) -> str:
    """Normalize text to lowercase ASCII alphanumerics for span matching."""
    return re.sub(r"[^a-z0-9]+", "", clean_ascii(text).lower())


def slugify_filename(text: str) -> str:
    return re.sub(r"[^a-z0-9]+", "-", clean_ascii(text).lower()).strip("-")


def org_timestamp(now: Optional[dt.datetime] = None) -> str:
    now = dt.datetime.now() if now is None else now
    return now.strftime("[%Y-%m-%d %a %H:%M]")


# ---------------------------------------------------------------------------
# Source-Agnostic Highlight Model & Source Protocol
# ---------------------------------------------------------------------------


@dataclasses.dataclass
class HighlightRecord:
    """Normalized highlight/note/bookmark record emitted by any HighlightSource."""

    index: int
    raw_header: str
    title: str
    author: str
    entry_type: str  # "Highlight" | "Note" | "Bookmark"
    page_start: Optional[int]
    page_end: Optional[int]
    loc_start: Optional[int]
    loc_end: Optional[int]
    timestamp: dt.datetime
    body: str
    chapter_hint: Optional[str] = None
    notes: list[str] = dataclasses.field(default_factory=list)


class HighlightSource(Protocol):
    """Protocol for e-reader highlight sources (Kindle, KOReader, etc.)."""

    def load(self) -> list[HighlightRecord]:
        """Return all parsed HighlightRecord entries in source order."""
        ...


# ---------------------------------------------------------------------------
# Kindle Clippings Source Adapter
# ---------------------------------------------------------------------------


def parse_kindle_header(raw_header: str) -> tuple[str, str]:
    """Extract (title, author) from a Kindle My Clippings.txt header line."""
    h = clean_ascii(raw_header).strip()
    # Anna's Archive "--" format: "Title -- Author -- Year -- Publisher -- hash -- ..."
    if " -- " in h:
        parts = [p.strip() for p in h.split(" -- ")]
        title = parts[0]
        author = parts[1] if len(parts) > 1 else "Unknown"
        if title.startswith("Shape Up Stop Running"):
            title = "Shape Up: Stop Running in Circles and Ship Work that Matters"
        return title, author

    # Standard trailing parenthetical "(Author)" — match LAST balanced (...) at end
    m = re.search(r"\(([^()]+)\)\s*$", h)
    if m:
        author = m.group(1).strip()
        title = h[: m.start()].strip()
        # Strip watermark domains like ";chenjin5.com"
        author_parts = [
            p.strip()
            for p in author.split(";")
            if p.strip() and not re.search(r"\.(com|org|net|io)$", p.strip(), re.I)
        ]
        author = ", ".join(author_parts) if author_parts else author
        # Strip recipient parentheticals like "(for Raymond Rhine)"
        title = re.sub(r"\s*\(for [^()]+\)\s*$", "", title, flags=re.I).strip()
        return title, author

    return h, "Unknown"


def parse_clippings_text(raw_text: str) -> list[HighlightRecord]:
    """Parse raw Kindle My Clippings.txt text into HighlightRecord entries."""
    entries: list[HighlightRecord] = []
    chunks = raw_text.replace("\r\n", "\n").split("==========")
    for idx, chunk in enumerate(chunks):
        chunk = chunk.replace("\ufeff", "").strip()
        if not chunk:
            continue
        lines = chunk.split("\n")
        if len(lines) < 2:
            continue
        raw_header = lines[0].replace("\ufeff", "").strip()
        meta_line = lines[1].strip()
        body_lines = lines[2:]
        if body_lines and body_lines[0].strip() == "":
            body_lines = body_lines[1:]
        body = clean_ascii("\n".join(body_lines)).strip()

        m = META_RE.match(meta_line)
        if not m:
            raise ValueError(f"Unparseable metadata line at chunk {idx}: {meta_line!r}")
        entry_type, loc_part, date_part = m.group(1), m.group(2), m.group(3).strip()

        pm = PAGE_RE.search(loc_part)
        page_start = int(pm.group(1)) if pm else None
        page_end = int(pm.group(2)) if (pm and pm.group(2)) else page_start

        lm = LOC_RE.search(loc_part)
        loc_start = int(lm.group(1)) if lm else None
        loc_end = int(lm.group(2)) if (lm and lm.group(2)) else loc_start

        ts = dt.datetime.strptime(date_part, "%A, %B %d, %Y %I:%M:%S %p")
        title, author = parse_kindle_header(raw_header)
        entries.append(
            HighlightRecord(
                index=idx,
                raw_header=raw_header,
                title=title,
                author=author,
                entry_type=entry_type,
                page_start=page_start,
                page_end=page_end,
                loc_start=loc_start,
                loc_end=loc_end,
                timestamp=ts,
                body=body,
            )
        )
    return entries


class KindleClippingsSource:
    """HighlightSource adapter for Kindle `My Clippings.txt` files."""

    def __init__(self, path: Path) -> None:
        self.path = path

    def load(self) -> list[HighlightRecord]:
        return parse_clippings_text(self.path.read_text(encoding="utf-8"))


# ---------------------------------------------------------------------------
# Deduplication & Note Pairing
# ---------------------------------------------------------------------------


def _ranges_overlap(
    a_s: Optional[int], a_e: Optional[int], b_s: Optional[int], b_e: Optional[int]
) -> bool:
    if a_s is None or b_s is None:
        return False
    ae = a_s if a_e is None else a_e
    be = b_s if b_e is None else b_e
    return a_s <= be and b_s <= ae


def _suffix_prefix_overlap(a: str, b: str, min_overlap: int = 20) -> int:
    na, nb = normalize_alnum(a), normalize_alnum(b)
    max_k = min(len(na), len(nb))
    for k in range(max_k, min_overlap - 1, -1):
        if na.endswith(nb[:k]):
            return k
    return 0


def deduplicate_and_pair(
    entries: Sequence[HighlightRecord],
) -> tuple[list[HighlightRecord], dict[str, int]]:
    """Deduplicate highlights (exact, substring, shifted-span) and pair notes across whole book."""
    highlights_raw = [e for e in entries if e.entry_type == "Highlight"]
    notes_raw = [e for e in entries if e.entry_type == "Note" and e.body]
    bookmarks = [e for e in entries if e.entry_type == "Bookmark"]

    stats: dict[str, int] = {
        "raw_highlights": len(highlights_raw),
        "raw_notes": len(notes_raw),
        "bookmarks_dropped": len(bookmarks),
        "empty_highlights_dropped": 0,
        "exact_dups_dropped": 0,
        "substring_dups_dropped": 0,
        "shifted_overlaps_dropped": 0,
        "unpaired_notes": 0,
    }

    non_empty: list[HighlightRecord] = []
    for h in highlights_raw:
        if not h.body:
            stats["empty_highlights_dropped"] += 1
            continue
        non_empty.append(dataclasses.replace(h, notes=list(h.notes)))

    kept: list[HighlightRecord] = []
    for h in non_empty:
        nh = normalize_alnum(h.body)
        replaced = False
        dropped = False
        for i, prev in enumerate(kept):
            np = normalize_alnum(prev.body)
            loc_ov = _ranges_overlap(prev.loc_start, prev.loc_end, h.loc_start, h.loc_end)
            page_ov = _ranges_overlap(prev.page_start, prev.page_end, h.page_start, h.page_end)
            near_pos = loc_ov or (prev.loc_start is None and h.loc_start is None and page_ov)

            if nh == np and near_pos:
                stats["exact_dups_dropped"] += 1
                dropped = True
                break
            if near_pos and nh in np:
                stats["substring_dups_dropped"] += 1
                dropped = True
                break
            if near_pos and np in nh:
                stats["substring_dups_dropped"] += 1
                kept[i] = h
                replaced = True
                break
            if near_pos and (
                _suffix_prefix_overlap(prev.body, h.body, 20) > 0
                or _suffix_prefix_overlap(h.body, prev.body, 20) > 0
            ):
                stats["shifted_overlaps_dropped"] += 1
                if len(nh) > len(np):
                    kept[i] = h
                    replaced = True
                else:
                    dropped = True
                break
        if not dropped and not replaced:
            kept.append(h)

    # Pair notes to highlights across whole book (range containment + timestamp proximity)
    for n in notes_raw:
        candidates: list[tuple[int, float, HighlightRecord]] = []
        for h in kept:
            contained = False
            if n.loc_start is not None and h.loc_start is not None:
                he = h.loc_start if h.loc_end is None else h.loc_end
                if h.loc_start - 2 <= n.loc_start <= he + 2:
                    contained = True
            elif n.page_start is not None and h.page_start is not None:
                he = h.page_start if h.page_end is None else h.page_end
                if h.page_start <= n.page_start <= he:
                    contained = True
            if contained:
                dt_sec = abs((n.timestamp - h.timestamp).total_seconds())
                order_bias = 0 if n.timestamp >= h.timestamp else 1
                candidates.append((order_bias, dt_sec, h))

        if candidates:
            candidates.sort(key=lambda x: (x[1], x[0]))
            candidates[0][2].notes.append(n.body)
        else:
            stats["unpaired_notes"] += 1

    return kept, stats


# ---------------------------------------------------------------------------
# Stdlib-Only EPUB XHTML DOM Renderer & TOC Parser
# ---------------------------------------------------------------------------


class _XhtmlTextRenderer(HTMLParser):
    """Render EPUB XHTML body to Org-friendly text and track #fragment anchor positions."""

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.out: list[str] = []
        self.skip_depth: int = 0
        self.in_body: bool = False
        self.saw_body: bool = False
        self.tag_stack: list[str] = []
        self.list_stack: list[list[object]] = []  # [tag_name, counter]
        self.anchor_rendered_pos: dict[str, int] = {}
        self._rendered_len: int = 0

    def _append(self, s: str) -> None:
        if not s:
            return
        self.out.append(s)
        self._rendered_len += len(s)

    def _ensure_newlines(self, n: int) -> None:
        tail = "".join(self.out[-4:])
        existing = 0
        for ch in reversed(tail):
            if ch == "\n":
                existing += 1
            elif ch == " ":
                continue
            else:
                break
        if existing < n and self.out:
            while self.out and self.out[-1] == " ":
                self.out.pop()
                self._rendered_len -= 1
            self._append("\n" * (n - existing))

    def handle_starttag(self, tag: str, attrs: list[tuple[str, Optional[str]]]) -> None:
        name = tag.lower()
        if name == "body":
            self.in_body = True
            self.saw_body = True
            return
        if name in SKIP_TAGS:
            self.skip_depth += 1
            return
        if self.skip_depth > 0:
            return

        # Record anchor IDs for fragment-level TOC slotting
        for k, v in attrs:
            if k in ("id", "name") and v and v not in self.anchor_rendered_pos:
                self.anchor_rendered_pos[v] = self._rendered_len

        if name == "br":
            while self.out and self.out[-1] == " ":
                self.out.pop()
                self._rendered_len -= 1
            self._append("\n")
            return

        if name in ("ul", "ol"):
            if not self.list_stack:
                self._ensure_newlines(2)
            self.list_stack.append([name, 0])
            self.tag_stack.append(name)
            return

        if name == "li":
            depth = max(0, len(self.list_stack) - 1)
            indent = "  " * depth
            if self.list_stack and self.list_stack[-1][0] == "ol":
                self.list_stack[-1][1] = int(self.list_stack[-1][1]) + 1
                marker = f"{indent}{self.list_stack[-1][1]}. "
            else:
                marker = f"{indent}- "
            self._ensure_newlines(1)
            self._append(marker)
            self.tag_stack.append(name)
            return

        if name in BLOCK_TAGS:
            in_li = bool(self.list_stack) and bool(self.tag_stack) and self.tag_stack[-1] == "li"
            if not in_li:
                self._ensure_newlines(2)
            self.tag_stack.append(name)
            return

        self.tag_stack.append(name)

    def handle_endtag(self, tag: str) -> None:
        name = tag.lower()
        if name == "body":
            self.in_body = False
            return
        if name in SKIP_TAGS:
            if self.skip_depth > 0:
                self.skip_depth -= 1
            return
        if self.skip_depth > 0:
            return

        if self.tag_stack and self.tag_stack[-1] == name:
            self.tag_stack.pop()

        if name in ("ul", "ol"):
            if self.list_stack:
                self.list_stack.pop()
            if not self.list_stack:
                self._ensure_newlines(2)
            return

        if name == "li":
            self._ensure_newlines(1)
            return

        if name in BLOCK_TAGS:
            in_li = bool(self.list_stack) and bool(self.tag_stack) and self.tag_stack[-1] == "li"
            if not in_li:
                self._ensure_newlines(2)

    def handle_data(self, data: str) -> None:
        if self.skip_depth > 0:
            return
        if self.saw_body and not self.in_body:
            return
        txt = re.sub(r"\s+", " ", clean_ascii(data))
        if not txt:
            return
        if txt == " " and (not self.out or self.out[-1].endswith(("\n", " "))):
            return
        if txt.startswith(" ") and (not self.out or self.out[-1].endswith(("\n", " "))):
            txt = txt.lstrip(" ")
        if txt:
            self._append(txt)


def render_xhtml_body(xhtml_bytes: bytes) -> tuple[str, str, list[int], dict[str, int]]:
    """Render XHTML body to formatted text, alnum string, index map, and anchor norm offsets."""
    renderer = _XhtmlTextRenderer()
    renderer.feed(xhtml_bytes.decode("utf-8", errors="replace"))
    renderer.close()

    raw_rendered = "".join(renderer.out)
    # Build mapping from raw_rendered index -> cleaned rendered index so anchor offsets stay exact
    # Step 1: track stripped leading whitespace and collapsed newlines simply via norm counts
    norm_prefix_at_raw: list[int] = [0] * (len(raw_rendered) + 1)
    n_count = 0
    for i, ch in enumerate(raw_rendered):
        cl = ch.lower()
        if "a" <= cl <= "z" or "0" <= cl <= "9":
            n_count += 1
        norm_prefix_at_raw[i + 1] = n_count

    anchor_norm_offsets: dict[str, int] = {}
    for aid, rpos in renderer.anchor_rendered_pos.items():
        clamped = min(max(rpos, 0), len(raw_rendered))
        anchor_norm_offsets[aid] = norm_prefix_at_raw[clamped]

    rendered = re.sub(r"[ \t]+\n", "\n", raw_rendered)
    rendered = re.sub(r"\n{3,}", "\n\n", rendered).strip()

    norm_chars: list[str] = []
    norm_to_rendered: list[int] = []
    for i, ch in enumerate(rendered):
        cl = ch.lower()
        if "a" <= cl <= "z" or "0" <= cl <= "9":
            norm_chars.append(cl)
            norm_to_rendered.append(i)
    return rendered, "".join(norm_chars), norm_to_rendered, anchor_norm_offsets


class _NavTocParser(HTMLParser):
    """Stdlib-only parser for EPUB3 <nav epub:type="toc"> outlines."""

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.in_toc_nav: bool = False
        self.found_toc_nav: bool = False
        self.ol_depth: int = 0
        self.in_a: bool = False
        self.cur_href: Optional[str] = None
        self.cur_text: list[str] = []
        self.entries: list[tuple[str, str, int]] = []  # (label, raw_href, depth)

    def handle_starttag(self, tag: str, attrs: list[tuple[str, Optional[str]]]) -> None:
        name = tag.lower()
        attr_map = dict(attrs)
        if name == "nav" and not self.found_toc_nav:
            epub_type = attr_map.get("epub:type") or attr_map.get("type") or ""
            if "toc" in epub_type.split() or not epub_type:
                self.in_toc_nav = True
                self.found_toc_nav = True
            return
        if not self.in_toc_nav:
            return
        if name == "ol":
            self.ol_depth += 1
        elif name == "a" and self.ol_depth > 0:
            self.in_a = True
            self.cur_href = attr_map.get("href")
            self.cur_text = []

    def handle_endtag(self, tag: str) -> None:
        name = tag.lower()
        if name == "nav" and self.in_toc_nav:
            self.in_toc_nav = False
            return
        if not self.in_toc_nav:
            return
        if name == "ol" and self.ol_depth > 0:
            self.ol_depth -= 1
        elif name == "a" and self.in_a:
            label = clean_ascii(re.sub(r"\s+", " ", "".join(self.cur_text))).strip()
            if label and self.cur_href:
                self.entries.append((label, unquote(self.cur_href), max(0, self.ol_depth - 1)))
            self.in_a = False
            self.cur_href = None
            self.cur_text = []

    def handle_data(self, data: str) -> None:
        if self.in_toc_nav and self.in_a:
            self.cur_text.append(data)


@dataclasses.dataclass
class TocEntry:
    title: str
    href: str
    fragment: str
    depth: int
    nov_idx: int
    anchor_norm_offset: int = 0


@dataclasses.dataclass
class SpineItem:
    spine_idx: int
    nov_idx: int
    idref: str
    href: str
    rendered: str
    norm: str
    norm_to_rendered: list[int]
    anchor_norm_offsets: dict[str, int]
    toc_title: Optional[str] = None


@dataclasses.dataclass
class EpubBook:
    path: Path
    spine: list[SpineItem]
    toc_entries: list[TocEntry]


def load_epub(epub_path: Path) -> EpubBook:
    """Load an EPUB's spine, nov.el indices (TOC at 0), TOC tree, and rendered XHTML."""
    with zipfile.ZipFile(epub_path) as z:
        container = ET.fromstring(z.read("META-INF/container.xml"))
        rootfile = container.find(".//{*}rootfile")
        if rootfile is None:
            raise ValueError(f"Missing rootfile in {epub_path}")
        opf_path = rootfile.attrib["full-path"]
        opf_dir = opf_path.rsplit("/", 1)[0] + "/" if "/" in opf_path else ""
        opf = ET.fromstring(z.read(opf_path))

        manifest: dict[str, tuple[str, str, str]] = {}
        for item in opf.findall(".//{*}manifest/{*}item"):
            manifest[item.attrib["id"]] = (
                unquote(item.attrib["href"]),
                item.attrib.get("media-type", ""),
                item.attrib.get("properties", ""),
            )

        spine_el = opf.find(".//{*}spine")
        if spine_el is None:
            raise ValueError(f"Missing spine in {epub_path}")
        toc_id = spine_el.attrib.get("toc")
        nav_id = next(
            (mid for mid, (_, _, props) in manifest.items() if "nav" in props.split()),
            None,
        )
        nov_toc_id = toc_id or nav_id

        spine_idrefs = [ir.attrib["idref"] for ir in spine_el.findall("{*}itemref")]

        # nov.el prepends nov_toc_id at index 0 and removes it from spine if present
        nov_order: list[str] = []
        if nov_toc_id and nov_toc_id in manifest:
            nov_order.append(nov_toc_id)
        for idref in spine_idrefs:
            if idref != nov_toc_id:
                nov_order.append(idref)
        idref_to_nov_idx = {idref: i for i, idref in enumerate(nov_order)}

        href_to_nov_idx: dict[str, int] = {}
        for idref, n_idx in idref_to_nov_idx.items():
            if idref in manifest:
                href = manifest[idref][0]
                full_href = os.path.normpath(opf_dir + href) if opf_dir else href
                href_to_nov_idx[full_href] = n_idx

        # Parse TOC (EPUB2 NCX first, fallback to EPUB3 NAV)
        raw_toc: list[tuple[str, str, str, int]] = []  # (title, full_href, frag, depth)
        href_to_title: dict[str, str] = {}
        if toc_id and toc_id in manifest:
            ncx_path = opf_dir + manifest[toc_id][0]
            ncx = ET.fromstring(z.read(ncx_path))
            ncx_dir = ncx_path.rsplit("/", 1)[0] + "/" if "/" in ncx_path else ""

            def walk_ncx(el: ET.Element, depth: int = 0) -> None:
                for np in el.findall("{*}navPoint"):
                    lbl_el = np.find("{*}navLabel/{*}text")
                    cnt_el = np.find("{*}content")
                    if lbl_el is not None and cnt_el is not None and lbl_el.text:
                        lbl = clean_ascii(lbl_el.text).strip()
                        src = unquote(cnt_el.attrib["src"])
                        href_part, _, frag = src.partition("#")
                        full_src = os.path.normpath(ncx_dir + href_part) if ncx_dir else href_part
                        raw_toc.append((lbl, full_src, frag, depth))
                        href_to_title.setdefault(full_src, lbl)
                    walk_ncx(np, depth + 1)

            nm = ncx.find("{*}navMap")
            if nm is not None:
                walk_ncx(nm, 0)
        elif nav_id and nav_id in manifest:
            nav_path = opf_dir + manifest[nav_id][0]
            nav_dir = nav_path.rsplit("/", 1)[0] + "/" if "/" in nav_path else ""
            nav_parser = _NavTocParser()
            nav_parser.feed(z.read(nav_path).decode("utf-8", errors="replace"))
            nav_parser.close()
            for lbl, raw_href, depth in nav_parser.entries:
                href_part, _, frag = raw_href.partition("#")
                full_src = os.path.normpath(nav_dir + href_part) if nav_dir else href_part
                raw_toc.append((lbl, full_src, frag, depth))
                href_to_title.setdefault(full_src, lbl)

        spine_items: list[SpineItem] = []
        spine_by_href: dict[str, SpineItem] = {}
        last_title: Optional[str] = None
        for s_idx, idref in enumerate(spine_idrefs):
            if idref not in manifest:
                continue
            href = manifest[idref][0]
            full_href = os.path.normpath(opf_dir + href) if opf_dir else href
            raw_bytes = z.read(full_href)
            rendered, norm, n2r, anchors = render_xhtml_body(raw_bytes)
            title = href_to_title.get(full_href)
            if title is not None:
                last_title = title
            item = SpineItem(
                spine_idx=s_idx,
                nov_idx=idref_to_nov_idx.get(idref, s_idx + 1),
                idref=idref,
                href=full_href,
                rendered=rendered,
                norm=norm,
                norm_to_rendered=n2r,
                anchor_norm_offsets=anchors,
                toc_title=title if title is not None else last_title,
            )
            spine_items.append(item)
            spine_by_href[full_href] = item

        toc_entries: list[TocEntry] = []
        for lbl, full_src, frag, depth in raw_toc:
            nov_idx = href_to_nov_idx.get(full_src)
            if nov_idx is None or nov_idx == 0:
                continue
            s_item = spine_by_href.get(full_src)
            anchor_off = 0
            if s_item is not None and frag and frag in s_item.anchor_norm_offsets:
                anchor_off = s_item.anchor_norm_offsets[frag]
            toc_entries.append(
                TocEntry(
                    title=lbl,
                    href=full_src,
                    fragment=frag,
                    depth=depth,
                    nov_idx=nov_idx,
                    anchor_norm_offset=anchor_off,
                )
            )

    return EpubBook(path=epub_path, spine=spine_items, toc_entries=toc_entries)


# ---------------------------------------------------------------------------
# Span Matching, Formatting Restoration, and Page-Split Merging
# ---------------------------------------------------------------------------


@dataclasses.dataclass
class MatchedHighlight:
    clipping: HighlightRecord
    spine_idx: Optional[int]
    nov_idx: Optional[int]
    n_start: Optional[int]
    n_end: Optional[int]
    formatted_text: str
    notes: list[str]
    chapter_title: Optional[str]
    pdf_page: Optional[int] = None
    merged_from: list[int] = dataclasses.field(default_factory=list)


def extract_formatted_span(item: SpineItem, n_start: int, n_end: int, raw_text: str) -> str:
    """Extract formatted text from item.rendered for norm span [n_start, n_end)."""
    rendered = item.rendered
    r_start = item.norm_to_rendered[n_start]
    r_end = item.norm_to_rendered[n_end - 1] + 1

    raw_s = raw_text.lstrip()
    while r_start > 0 and rendered[r_start - 1] in '"\'([':
        if raw_s and rendered[r_start - 1] == raw_s[0]:
            r_start -= 1
            raw_s = raw_s[1:]
        else:
            break

    while r_end < len(rendered) and rendered[r_end] in '.,;:!?"\')]':
        ch = rendered[r_end]
        if ch in ".,;:!?" or raw_text.rstrip().endswith(ch):
            r_end += 1
        else:
            break

    line_start = rendered.rfind("\n", 0, r_start) + 1
    prefix = rendered[line_start:r_start]
    snippet = rendered[r_start:r_end]
    if re.fullmatch(r"\s*(?:- |\d+\. )", prefix):
        if "\n- " in snippet or re.search(r"\n\s*\d+\. ", snippet):
            r_start = line_start
            snippet = rendered[r_start:r_end]

    snippet = snippet.strip()
    snippet = re.sub(r"([a-z,])\n\n([a-z])", r"\1 \2", snippet)
    escaped_lines = [
        ("," + line) if (line.startswith("* ") or line.startswith("#+")) else line
        for line in snippet.split("\n")
    ]
    return "\n".join(escaped_lines)


def match_highlights_to_epub(
    highlights: Sequence[HighlightRecord], epub: EpubBook
) -> tuple[list[MatchedHighlight], float]:
    """Match highlights to EPUB spine spans and reconstruct DOM formatting."""
    matched: list[MatchedHighlight] = []
    hits = 0
    for h in highlights:
        q = normalize_alnum(h.body)
        found: Optional[tuple[SpineItem, int, int]] = None
        if q:
            for item in epub.spine:
                pos = item.norm.find(q)
                if pos != -1:
                    found = (item, pos, pos + len(q))
                    break
            if found is None and len(q) >= 40:
                head, tail = q[:25], q[-25:]
                for item in epub.spine:
                    p1 = item.norm.find(head)
                    if p1 != -1:
                        p2 = item.norm.find(tail, p1 + 25, p1 + int(len(q) * 1.3) + 50)
                        if p2 != -1:
                            found = (item, p1, p2 + len(tail))
                            break
        if found is not None:
            hits += 1
            item, ns, ne = found
            fmt = extract_formatted_span(item, ns, ne, h.body)
            matched.append(
                MatchedHighlight(
                    clipping=h,
                    spine_idx=item.spine_idx,
                    nov_idx=item.nov_idx,
                    n_start=ns,
                    n_end=ne,
                    formatted_text=fmt,
                    notes=list(h.notes),
                    chapter_title=item.toc_title,
                    pdf_page=h.page_start,
                    merged_from=[h.index],
                )
            )
        else:
            matched.append(
                MatchedHighlight(
                    clipping=h,
                    spine_idx=None,
                    nov_idx=None,
                    n_start=None,
                    n_end=None,
                    formatted_text=escape_org_quote_text(h.body),
                    notes=list(h.notes),
                    chapter_title=h.chapter_hint,
                    pdf_page=h.page_start,
                    merged_from=[h.index],
                )
            )
    rate = (hits / len(highlights)) if highlights else 1.0
    return matched, rate


def _ends_sentence(text: str) -> bool:
    return bool(re.search(r'[.!?]["\')\]]*$', text.rstrip()))


def _starts_lowercase(text: str) -> bool:
    t = text.lstrip('"\'([ \t\n')
    return bool(t and t[0].islower())


def merge_page_splits(
    matched: Sequence[MatchedHighlight], epub: EpubBook
) -> tuple[list[MatchedHighlight], list[dict[str, object]]]:
    """Merge consecutive highlights split across page boundaries using EPUB span adjacency."""
    in_epub = [m for m in matched if m.spine_idx is not None]
    unmatched = [m for m in matched if m.spine_idx is None]
    in_epub.sort(key=lambda m: (m.spine_idx or 0, m.n_start or 0, m.n_end or 0))

    spine_by_idx = {s.spine_idx: s for s in epub.spine}
    merged: list[MatchedHighlight] = []
    merge_log: list[dict[str, object]] = []

    for cur in in_epub:
        if not merged:
            merged.append(cur)
            continue
        prev = merged[-1]
        if (
            prev.spine_idx == cur.spine_idx
            and prev.spine_idx is not None
            and prev.n_start is not None
            and prev.n_end is not None
            and cur.n_start is not None
            and cur.n_end is not None
        ):
            gap = cur.n_start - prev.n_end
            dt_sec = abs((cur.clipping.timestamp - prev.clipping.timestamp).total_seconds())
            item = spine_by_idx[prev.spine_idx]
            between = ""
            if gap > 0:
                between = item.rendered[
                    item.norm_to_rendered[prev.n_end - 1] + 1 : item.norm_to_rendered[cur.n_start]
                ]
            a_ends = _ends_sentence(prev.formatted_text)
            b_lower = _starts_lowercase(cur.formatted_text)

            should_merge = False
            reason = ""
            if gap <= 0:
                should_merge = True
                reason = f"overlapping/contiguous (gap={gap}, dt={int(dt_sec)}s)"
            elif gap <= 15 and (not a_ends) and b_lower and "\n\n" not in between:
                should_merge = True
                reason = f"mid-sentence page-break drop (gap={gap}, between={between!r}, dt={int(dt_sec)}s)"

            if should_merge:
                new_start = min(prev.n_start, cur.n_start)
                new_end = max(prev.n_end, cur.n_end)
                combined_raw = prev.clipping.body + " " + cur.clipping.body
                new_fmt = extract_formatted_span(item, new_start, new_end, combined_raw)
                merge_log.append({
                    "chapter": prev.chapter_title,
                    "reason": reason,
                    "part1_tail": prev.clipping.body[-60:],
                    "part2_head": cur.clipping.body[:60],
                    "merged_indices": prev.merged_from + cur.merged_from,
                })
                prev.n_start = new_start
                prev.n_end = new_end
                prev.formatted_text = new_fmt
                prev.clipping = dataclasses.replace(prev.clipping, body=combined_raw)
                for n in cur.notes:
                    if n not in prev.notes:
                        prev.notes.append(n)
                prev.merged_from.extend(cur.merged_from)
                continue
        merged.append(cur)

    return merged + unmatched, merge_log


def escape_org_quote_text(text: str) -> str:
    return "\n".join(
        ("," + line) if (line.startswith("* ") or line.startswith("#+")) else line
        for line in text.strip().split("\n")
    )


def merge_heuristic_splits(
    highlights: Sequence[HighlightRecord],
) -> tuple[list[MatchedHighlight], list[dict[str, object]]]:
    """Conservative heuristic page-split merger for books without a matching EPUB."""
    merged: list[MatchedHighlight] = []
    merge_log: list[dict[str, object]] = []
    for h in highlights:
        fmt = escape_org_quote_text(h.body)
        cur = MatchedHighlight(
            clipping=h,
            spine_idx=None,
            nov_idx=None,
            n_start=None,
            n_end=None,
            formatted_text=fmt,
            notes=list(h.notes),
            chapter_title=h.chapter_hint,
            pdf_page=h.page_start,
            merged_from=[h.index],
        )
        if merged:
            prev = merged[-1]
            dt_sec = abs((h.timestamp - prev.clipping.timestamp).total_seconds())
            loc_adj = False
            if prev.clipping.loc_end is not None and h.loc_start is not None:
                loc_adj = 0 <= (h.loc_start - prev.clipping.loc_end) <= 3
            elif prev.clipping.page_end is not None and h.page_start is not None:
                loc_adj = 0 <= (h.page_start - prev.clipping.page_end) <= 1

            if (
                loc_adj
                and dt_sec <= 180
                and (not _ends_sentence(prev.formatted_text))
                and _starts_lowercase(cur.formatted_text)
            ):
                combined = prev.formatted_text.rstrip() + " " + cur.formatted_text.lstrip()
                merge_log.append({
                    "reason": f"heuristic mid-sentence split (dt={int(dt_sec)}s)",
                    "part1_tail": prev.formatted_text[-60:],
                    "part2_head": cur.formatted_text[:60],
                    "merged_indices": prev.merged_from + cur.merged_from,
                })
                prev.formatted_text = combined
                prev.clipping = dataclasses.replace(
                    prev.clipping,
                    body=combined,
                    loc_end=h.loc_end,
                    page_end=h.page_end,
                )
                for n in cur.notes:
                    if n not in prev.notes:
                        prev.notes.append(n)
                prev.merged_from.extend(cur.merged_from)
                continue
        merged.append(cur)
    return merged, merge_log


# ---------------------------------------------------------------------------
# Org-noter Full Outline Skeleton & Quote Rendering
# ---------------------------------------------------------------------------


def render_quote_block(m: MatchedHighlight) -> str:
    lines = ["#+begin_quote", m.formatted_text, "#+end_quote"]
    for note in m.notes:
        lines.append("")
        lines.append(note)
    return "\n".join(lines)


def _slot_quote_to_toc_index(
    m: MatchedHighlight, toc_entries: Sequence[TocEntry]
) -> Optional[int]:
    """Find the best TOC entry index for a matched EPUB highlight."""
    if m.nov_idx is None or not toc_entries:
        return None
    q_pos = 0 if m.n_start is None else m.n_start

    # Prefer entries in the exact same spine file whose anchor <= q_pos
    same_file = [
        (i, entry) for i, entry in enumerate(toc_entries) if entry.nov_idx == m.nov_idx
    ]
    if same_file:
        chosen = same_file[0][0]
        for i, entry in same_file:
            if entry.anchor_norm_offset <= q_pos:
                chosen = i
        return chosen

    # Otherwise choose the last TOC entry whose nov_idx < m.nov_idx
    prior = [i for i, entry in enumerate(toc_entries) if entry.nov_idx < m.nov_idx]
    if prior:
        return prior[-1]
    return 0


def build_epub_notes_section(
    matched: Sequence[MatchedHighlight],
    epub: EpubBook,
    noter_doc_rel: str,
    notes_heading: str = "* TODO [#2] Notes :ATTACH:",
    full_skeleton: bool = True,
) -> str:
    """Build Org-noter Notes section with full TOC outline skeleton and slotted quotes."""
    spine_len = len(epub.spine)
    for entry in epub.toc_entries:
        if not (1 <= entry.nov_idx <= spine_len):
            raise ValueError(
                f"TOC entry {entry.title!r} has out-of-range nov_idx={entry.nov_idx} (1..{spine_len})"
            )

    by_toc: dict[int, list[MatchedHighlight]] = {}
    unmatched: list[MatchedHighlight] = []
    for m in matched:
        t_idx = _slot_quote_to_toc_index(m, epub.toc_entries)
        if t_idx is None:
            unmatched.append(m)
        else:
            by_toc.setdefault(t_idx, []).append(m)

    first_nov = next((m.nov_idx for m in matched if m.nov_idx is not None), 1)
    out = [
        notes_heading,
        ":PROPERTIES:",
        f":NOTER_DOCUMENT: {noter_doc_rel}",
        f":NOTER_PAGE: {first_nov}",
        ":END:",
    ]

    if full_skeleton and epub.toc_entries:
        for i, entry in enumerate(epub.toc_entries):
            stars = "*" * (2 + entry.depth)
            out.append(f"{stars} {entry.title}")
            out.append(":PROPERTIES:")
            out.append(f":NOTER_PAGE: {entry.nov_idx}")
            out.append(":END:")
            for m in by_toc.get(i, ()):
                out.append("")
                out.append(render_quote_block(m))
            if i in by_toc:
                out.append("")
    else:
        # Sparse fallback (or EPUB with empty TOC)
        groups: list[tuple[Optional[int], str, list[MatchedHighlight]]] = []
        for m in matched:
            key_idx = m.nov_idx
            key_title = m.chapter_title or "Unmatched"
            if groups and groups[-1][0] == key_idx and groups[-1][1] == key_title:
                groups[-1][2].append(m)
            else:
                groups.append((key_idx, key_title, [m]))
        for nov_idx, ch_title, items in groups:
            out.append(f"** {ch_title}")
            if nov_idx is not None:
                out.append(":PROPERTIES:")
                out.append(f":NOTER_PAGE: {nov_idx}")
                out.append(":END:")
            for m in items:
                out.append("")
                out.append(render_quote_block(m))
            out.append("")
        unmatched = []

    if unmatched:
        out.append("** Unmatched")
        for m in unmatched:
            out.append("")
            out.append(render_quote_block(m))
        out.append("")

    return "\n".join(out).rstrip() + "\n"


def build_pdf_notes_section(
    matched: Sequence[MatchedHighlight],
    noter_doc_rel: str,
    toc: Sequence[tuple[str, int, int]],
    notes_heading: str = "* TODO [#2] Notes :ATTACH:",
    full_skeleton: bool = True,
) -> str:
    """Build Org-noter Notes section for a PDF with full TOC outline skeleton."""
    # Identify leaf chapters (non-Part / non-Appendices containers) for slotting quotes
    leaf_chapters = [
        (i, title, page, level)
        for i, (title, page, level) in enumerate(toc)
        if not title.startswith(("Part ", "Appendices"))
    ]

    def find_chapter_idx(page: Optional[int]) -> int:
        if page is None or not leaf_chapters:
            return leaf_chapters[0][0] if leaf_chapters else 0
        chosen = leaf_chapters[0][0]
        for idx, _title, start_p, _lvl in leaf_chapters:
            if start_p <= page:
                chosen = idx
            else:
                break
        return chosen

    by_chapter: dict[int, list[MatchedHighlight]] = {}
    for m in matched:
        cidx = find_chapter_idx(m.pdf_page)
        by_chapter.setdefault(cidx, []).append(m)

    for items in by_chapter.values():
        items.sort(key=lambda m: (m.pdf_page or 0, m.spine_idx or 0, m.n_start or 0))

    populated_leaves = set(by_chapter.keys())
    populated_parents: set[int] = set()
    cur_parent: Optional[int] = None
    for i, (title, _p, lvl) in enumerate(toc):
        if lvl == 2 and title.startswith(("Part ", "Appendices")):
            cur_parent = i
        elif lvl == 2:
            cur_parent = None
        elif lvl == 3 and i in populated_leaves and cur_parent is not None:
            populated_parents.add(cur_parent)

    pdf_pages = [m.pdf_page for m in matched if m.pdf_page is not None]
    first_page = min(pdf_pages) if pdf_pages else 1
    out = [
        notes_heading,
        ":PROPERTIES:",
        f":NOTER_DOCUMENT: {noter_doc_rel}",
        f":NOTER_PAGE: {first_page}",
        ":END:",
    ]
    for i, (title, page, lvl) in enumerate(toc):
        if not full_skeleton and i not in populated_parents and i not in populated_leaves:
            continue
        out.append(f"{'*' * lvl} {title}")
        out.append(":PROPERTIES:")
        out.append(f":NOTER_PAGE: {page}")
        out.append(":END:")
        if i in by_chapter:
            for m in by_chapter[i]:
                out.append("")
                out.append(render_quote_block(m))
            out.append("")
    return "\n".join(out).rstrip() + "\n"


def build_flat_notes_section(
    matched: Sequence[MatchedHighlight], notes_heading: str
) -> str:
    out = [notes_heading]
    for m in matched:
        out.append("")
        out.append(render_quote_block(m))
    return "\n".join(out).rstrip() + "\n"


# ---------------------------------------------------------------------------
# Org File Helpers
# ---------------------------------------------------------------------------


def update_existing_notes_section(org_path: Path, notes_section: str) -> None:
    """Replace the `* [TODO ...] Notes...` section in an existing Org file."""
    text = org_path.read_text(encoding="utf-8")
    now_ts = org_timestamp()
    text = re.sub(r"^:LAST_MODIFIED:.*$", f":LAST_MODIFIED: {now_ts}", text, flags=re.M)
    pat = re.compile(
        r"^\* (?:TODO )?(?:\[#\d\] )?Notes(?: :ATTACH:)?\n[\s\S]*?(?=^\* |\Z)",
        re.M,
    )
    if not pat.search(text):
        raise RuntimeError(f"Could not find Notes heading in {org_path}")
    text = pat.sub(notes_section, text, count=1)
    org_path.write_text(text, encoding="utf-8")


def write_new_book_note(
    org_path: Path,
    node_id: str,
    cite_key: str,
    author: str,
    title: str,
    notes_section: str,
    author_link: Optional[str] = None,
    created_ts: Optional[str] = None,
) -> None:
    now_ts = org_timestamp()
    created = now_ts if created_ts is None else created_ts
    dir_rel = f"attachments/{node_id[:2]}/{node_id[2:]}"
    author_str = author if author_link is None else author_link
    content = f""":PROPERTIES:
:ROAM_REFS: @{cite_key}
:ID:       {node_id}
:LAST_MODIFIED: {now_ts}
:CREATED:  {created}
:DIR:      {dir_rel}
:END:
#+title: {author} | {title}
#+hugo_custom_front_matter: :slug "{node_id}"
#+date: {created}
#+filetags: :hastodo:reference:

{author_str}, [cite:@{cite_key}]

* TODO [#2] Summary
* TODO [#2] Thoughts
{notes_section}* Bibliography
#+print_bibliography:
* TODO [#2] Flashcards :noexport:
"""
    org_path.write_text(content, encoding="utf-8")


def attach_file_to_dir(
    notes_dir: Path, src: Path, rel_dir: str, dest_filename: str
) -> str:
    dest_dir = notes_dir / rel_dir
    dest_dir.mkdir(parents=True, exist_ok=True)
    dest = dest_dir / dest_filename
    shutil.copy2(src, dest)
    return f"{rel_dir}/{dest_filename}"


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------


def _cmd_list(args: argparse.Namespace) -> int:
    source = KindleClippingsSource(Path(args.clippings))
    entries = source.load()
    counts: dict[str, dict[str, int]] = {}
    for e in entries:
        c = counts.setdefault(e.title, {"Highlight": 0, "Note": 0, "Bookmark": 0})
        c[e.entry_type] = c.get(e.entry_type, 0) + 1
    for title, c in sorted(counts.items(), key=lambda kv: -kv[1]["Highlight"]):
        print(
            f"{c['Highlight']:4d} highlights | {c['Note']:2d} notes | "
            f"{c['Bookmark']:2d} bookmarks | {title}"
        )
    return 0


def _cmd_skeleton(args: argparse.Namespace) -> int:
    epub = load_epub(Path(args.epub))
    noter_doc = args.noter_doc or Path(args.epub).name
    section = build_epub_notes_section(
        matched=[],
        epub=epub,
        noter_doc_rel=noter_doc,
        notes_heading=args.heading,
        full_skeleton=True,
    )
    sys.stdout.write(section)
    return 0


def _cmd_import(args: argparse.Namespace) -> int:
    source = KindleClippingsSource(Path(args.clippings))
    all_entries = source.load()
    book_entries = [
        e for e in all_entries if args.book.lower() in e.title.lower()
    ]
    if not book_entries:
        print(f"No clippings matched book filter: {args.book!r}", file=sys.stderr)
        return 1

    highlights, dedup_stats = deduplicate_and_pair(book_entries)
    org_path = Path(args.org)
    notes_dir = Path(args.notes_dir)

    if args.epub:
        epub = load_epub(Path(args.epub))
        matched, rate = match_highlights_to_epub(highlights, epub)
        merged, merges = merge_page_splits(matched, epub)
        if org_path.exists():
            txt = org_path.read_text(encoding="utf-8")
            m_dir = re.search(r"^:DIR:\s+(\S+)", txt, re.M)
            m_id = re.search(r"^:ID:\s+(\S+)", txt, re.M)
            node_id = m_id.group(1) if m_id else str(uuid.uuid4())
            rel_dir = m_dir.group(1) if m_dir else f"attachments/{node_id[:2]}/{node_id[2:]}"
        else:
            node_id = str(uuid.uuid4())
            rel_dir = f"attachments/{node_id[:2]}/{node_id[2:]}"
        dest_name = args.dest_name or f"{slugify_filename(book_entries[0].title)}.epub"
        rel_doc = f"{rel_dir}/{dest_name}"
        notes_section = build_epub_notes_section(
            merged,
            epub=epub,
            noter_doc_rel=rel_doc,
            notes_heading=args.heading,
            full_skeleton=not args.quotes_only_outline,
        )
        if not args.dry_run:
            if args.attach:
                attach_file_to_dir(notes_dir, Path(args.epub), rel_dir, dest_name)
            if org_path.exists():
                update_existing_notes_section(org_path, notes_section)
            else:
                cite_key = args.cite_key or f"{slugify_filename(book_entries[0].author)}_{slugify_filename(book_entries[0].title)}"
                write_new_book_note(
                    org_path=org_path,
                    node_id=node_id,
                    cite_key=cite_key,
                    author=book_entries[0].author,
                    title=book_entries[0].title,
                    notes_section=notes_section,
                )
        summary = {
            "book": book_entries[0].title,
            "org_file": str(org_path),
            "dedup": dedup_stats,
            "match_rate": round(rate, 4),
            "merges": len(merges),
            "final_quotes": len(merged),
            "toc_headings": len(epub.toc_entries),
            "attachment": rel_doc,
            "dry_run": args.dry_run,
        }
    else:
        merged, merges = merge_heuristic_splits(highlights)
        notes_section = build_flat_notes_section(merged, notes_heading=args.heading)
        if not args.dry_run:
            if org_path.exists():
                update_existing_notes_section(org_path, notes_section)
            else:
                node_id = str(uuid.uuid4())
                cite_key = args.cite_key or f"{slugify_filename(book_entries[0].author)}_{slugify_filename(book_entries[0].title)}"
                write_new_book_note(
                    org_path=org_path,
                    node_id=node_id,
                    cite_key=cite_key,
                    author=book_entries[0].author,
                    title=book_entries[0].title,
                    notes_section=notes_section,
                )
        summary = {
            "book": book_entries[0].title,
            "org_file": str(org_path),
            "dedup": dedup_stats,
            "merges": len(merges),
            "final_quotes": len(merged),
            "dry_run": args.dry_run,
        }

    print(json.dumps(summary, indent=2))
    return 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="import-ereader-highlights.py",
        description=(
            "Import e-reader highlights into Org-roam / org-noter notes with "
            "full TOC skeletons, DOM formatting restoration, and page-split merging."
        ),
    )
    sub = parser.add_subparsers(dest="command", required=True)

    p_list = sub.add_parser("list", help="List books and highlight counts in a clippings file")
    p_list.add_argument("--clippings", required=True, help="Path to Kindle My Clippings.txt")
    p_list.set_defaults(func=_cmd_list)

    p_skel = sub.add_parser("skeleton", help="Print an org-noter full TOC skeleton for an EPUB")
    p_skel.add_argument("--epub", required=True, help="Path to EPUB file")
    p_skel.add_argument("--noter-doc", help="Relative :NOTER_DOCUMENT: path (default: EPUB basename)")
    p_skel.add_argument("--heading", default="* TODO [#2] Notes :ATTACH:", help="Top-level Notes heading")
    p_skel.set_defaults(func=_cmd_skeleton)

    p_imp = sub.add_parser("import", help="Import highlights for one book into an Org note")
    p_imp.add_argument("--source", choices=("kindle",), default="kindle", help="Highlight source format")
    p_imp.add_argument("--clippings", required=True, help="Path to Kindle My Clippings.txt")
    p_imp.add_argument("--book", required=True, help="Case-insensitive substring matching book title")
    p_imp.add_argument("--org", required=True, help="Target .org note path")
    p_imp.add_argument("--notes-dir", default="/home/cashpw/proj/notes", help="Root org-roam notes directory")
    p_imp.add_argument("--epub", help="Matching Calibre/local EPUB for TOC skeleton & DOM formatting")
    p_imp.add_argument("--dest-name", help="Attachment filename under :DIR: (default: slugified title)")
    p_imp.add_argument("--attach", action="store_true", help="Copy EPUB into :DIR: attachment directory")
    p_imp.add_argument("--cite-key", help="BibTeX cite key when creating a new book note")
    p_imp.add_argument("--heading", default="* TODO [#2] Notes :ATTACH:", help="Top-level Notes heading")
    p_imp.add_argument(
        "--quotes-only-outline",
        action="store_true",
        help="Emit only TOC chapters that contain quotes instead of the full TOC skeleton",
    )
    p_imp.add_argument("--dry-run", action="store_true", help="Parse and match without writing files")
    p_imp.set_defaults(func=_cmd_import)

    return parser


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    return int(args.func(args))


if __name__ == "__main__":
    raise SystemExit(main())
