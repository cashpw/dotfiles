#!/usr/bin/env python3
"""Incremental Org-fc flashcard indexer emitting Emacs Lisp S-expressions.

Matches org-fc's awk/index.awk parsing state machine and output schema while
caching per-file parsed S-expressions by (mtime_ns, size) in an optional JSON
cache file.  Stdlib-only Python 3.10+.
"""

from __future__ import annotations

import json
import os
import stat
import sys
from types import MappingProxyType

CACHE_VERSION = 2

# Compiled lazily only when at least one file needs parsing.
_REGEXES: dict | None = None


def _get_regexes():
    global _REGEXES
    if _REGEXES is None:
        import re

        _REGEXES = {
            "filetags": re.compile(r"^#\+(?:FILETAGS|filetags):[ \t]+(.*)"),
            "title": re.compile(r"^#\+(?:TITLE|title):[ \t]+(.*)"),
            "heading": re.compile(r"^(\*+)[ \t]+(.*)$"),
            "tags": re.compile(r"^(.*)[ \t]+(:(?:[A-Za-z0-9_@#%]+:)+)$"),
            "prop": re.compile(r"^[ \t]*:([a-zA-Z0-9_]+):[ \t]*(.+)$"),
            "sep": re.compile(r"^\|[-+]+\|$"),
            "iso": re.compile(
                r"^(\d{4})-(\d{2})-(\d{2})T(\d{2}):(\d{2}):(\d{2})Z$"
            ),
        }
    return _REGEXES


def escape_elisp(s: str) -> str:
    """Escape a Python string as an Emacs Lisp double-quoted string literal."""
    escaped = (
        s.replace("\\", "\\\\")
        .replace('"', '\\"')
        .replace("\n", "\\n")
        .replace("\r", "\\r")
    )
    return f'"{escaped}"'


def combine_tags(t1: str, t2: str) -> str:
    """Combine two colon-delimited Org tag strings identically to utils.awk."""
    if not t1:
        return t2
    if not t2:
        return t1
    return t1[:-1] + t2


def maybe_parse_time_sexp(val: str) -> str | None:
    """Convert an ISO-8601 UTC timestamp to Emacs (high16 low16), or None."""
    if len(val) == 20 and val[19] == "Z" and val[4] == "-" and val[10] == "T":
        m = _get_regexes()["iso"].match(val)
        if m:
            from datetime import datetime, timezone

            dt = datetime(
                int(m.group(1)),
                int(m.group(2)),
                int(m.group(3)),
                int(m.group(4)),
                int(m.group(5)),
                int(m.group(6)),
                tzinfo=timezone.utc,
            )
            ts = int(dt.timestamp())
            return f"({ts >> 16} {ts & 0xFFFF})"
    return None


def parse_time_sexp(val: str) -> str:
    """Convert an ISO-8601 UTC timestamp to Emacs (high16 low16) S-expression."""
    return maybe_parse_time_sexp(val) or "(0 0)"


def parse_org_file_to_sexp(filepath: str, cfg: dict[str, str]) -> str | None:
    """Parse one .org file using awk/index.awk's exact state machine.

    Returns the file S-expression string, or None when the file contains no
    indexed flashcards.
    """
    try:
        with open(filepath, "rb") as fb:
            raw = fb.read()
    except OSError:
        return None

    created_prop = cfg["created_property"]
    created_needle = f":{created_prop}:".encode("utf-8")
    # Fast byte-level prefilter mirroring `grep -l "^[ \t]*:<created_prop>:"`.
    if created_needle not in raw:
        return None

    rx = _get_regexes()
    re_filetags = rx["filetags"]
    re_title = rx["title"]
    re_heading = rx["heading"]
    re_tags = rx["tags"]
    re_prop = rx["prop"]
    re_sep = rx["sep"]

    fc_tag = f":{cfg['fc_tag']}:"
    suspended_tag = f":{cfg['suspended_tag']}:"
    review_data_drawer = f":{cfg['review_data_drawer']}:"
    algo_prop = cfg["algo_property"]
    type_prop = cfg["type_property"]
    cloze_type_prop = cfg["cloze_type_property"]

    text = raw.decode("utf-8", errors="replace")
    state = 0
    parent_tags: dict[int, str] = {0: ""}
    file_title = ""
    level = 0
    title = ""
    suspended = False
    properties: dict[str, str] = {}
    rd_cols: list[str] = []
    rd_rows: list[dict[str, str]] = []
    card_sexps: list[str] = []

    for line in text.splitlines():
        if not line:
            continue
        first = line[0]
        if first == "#":
            if line.startswith("#+"):
                m = re_filetags.match(line)
                if m:
                    parent_tags[0] = combine_tags(m.group(1).strip(), parent_tags[0])
                    continue
                m = re_title.match(line)
                if m:
                    file_title = m.group(1)
                    continue
        elif first == "*":
            m = re_heading.match(line)
            if m:
                level = len(m.group(1))
                title = m.group(2)
                tags = ""
                mb = re_tags.match(title)
                if mb:
                    title = mb.group(1).rstrip(" \t")
                    tags = mb.group(2)
                # Clear deeper ancestor levels so non-parent headings never leak tags.
                for stale in [k for k in parent_tags if k >= level]:
                    del parent_tags[stale]
                parent_tags[level] = tags
                if fc_tag in tags:
                    state = 1
                    suspended = suspended_tag in tags
                continue

        if state == 0 or state == 6:
            continue

        if state == 1:
            if ":PROPERTIES:" in line:
                state = 2
                properties = {algo_prop: "nil"}
            continue

        if state == 2:
            if ":END:" in line:
                state = 3
            else:
                mp = re_prop.match(line)
                if mp:
                    properties[mp.group(1)] = mp.group(2).strip()
            continue

        if state == 3:
            if review_data_drawer in line:
                rd_cols = []
                rd_rows = []
                state = 4
            continue

        if state == 4:
            if first == "|" and line[-1] == "|":
                if re_sep.match(line):
                    state = 5
                else:
                    rd_cols = [p.strip(" \t") for p in line.split("|")[1:-1]]
            continue

        if state == 5:
            if first == "|" and line[-1] == "|":
                parts = line.split("|")
                if len(parts) == len(rd_cols) + 2:
                    rd_rows.append(
                        {
                            col: cell.strip(" \t")
                            for col, cell in zip(rd_cols, parts[1:-1])
                        }
                    )
            elif ":END:" in line:
                state = 6
                inherited_tags = ""
                for i in range(level):
                    inherited_tags = combine_tags(
                        inherited_tags, parent_tags.get(i, "")
                    )
                local_tags = parent_tags.get(level, "")
                cloze_part = (
                    f" :cloze-type {properties[cloze_type_prop]}"
                    if cloze_type_prop in properties
                    else ""
                )
                pos_parts = []
                for row in rd_rows:
                    fields = []
                    for col in rd_cols:
                        val = row[col]
                        t_sexp = maybe_parse_time_sexp(val)
                        if t_sexp is not None:
                            val = t_sexp
                        elif col == "position":
                            val = escape_elisp(val)
                        elif not val:
                            val = "nil"
                        fields.append(f":{col} {val}")
                    pos_parts.append("(" + " ".join(fields) + ")")
                card_sexps.append(
                    f"(:id {escape_elisp(properties.get('ID', ''))}"
                    f" :title {escape_elisp(title)}"
                    f" :algo {properties.get(algo_prop, 'nil')}"
                    f" :type {properties.get(type_prop, 'nil')}"
                    f"{cloze_part}"
                    f" :created {parse_time_sexp(properties.get(created_prop, ''))}"
                    f" :suspended {'t' if suspended else 'nil'}"
                    f" :inherited-tags {escape_elisp(inherited_tags)}"
                    f" :local-tags {escape_elisp(local_tags)}"
                    f" :positions ({' '.join(pos_parts)}))"
                )
            continue

    if not card_sexps:
        return None
    title_sexp = escape_elisp(file_title) if file_title else "nil"
    return (
        f"(:path {escape_elisp(filepath)}"
        f" :cards ({' '.join(card_sexps)})"
        f" :title {title_sexp})"
    )


def scan_paths(
    input_paths: list[str],
) -> tuple[list[tuple[str, int, int]], list[str]]:
    """Collect (path, mtime_ns, size) for .org files under input_paths.

    Supports both explicit file paths and directories (recursively skipping
    dot-prefixed files/directories, following symlinks with cycle detection).
    Returns (files, scanned_dir_prefixes).
    """
    results: list[tuple[str, int, int]] = []
    seen_files: set[str] = set()
    scanned_dirs: list[str] = []
    visited_dir_inodes: set[tuple[int, int]] = set()

    for raw_path in input_paths:
        path = os.path.expanduser(raw_path)
        try:
            st = os.stat(path)
        except OSError:
            continue

        if stat.S_ISREG(st.st_mode):
            if path not in seen_files:
                seen_files.add(path)
                results.append((path, st.st_mtime_ns, st.st_size))
        elif stat.S_ISDIR(st.st_mode):
            norm_dir = os.path.normpath(path)
            scanned_dirs.append(norm_dir + os.sep)
            stack = [norm_dir]
            visited_dir_inodes.add((st.st_dev, st.st_ino))
            while stack:
                cur = stack.pop()
                try:
                    with os.scandir(cur) as it:
                        for entry in it:
                            name = entry.name
                            if name.startswith("."):
                                continue
                            try:
                                if entry.is_dir(follow_symlinks=True):
                                    if entry.is_symlink():
                                        est = entry.stat(follow_symlinks=True)
                                        inode_key = (est.st_dev, est.st_ino)
                                        if inode_key in visited_dir_inodes:
                                            continue
                                        visited_dir_inodes.add(inode_key)
                                    stack.append(entry.path)
                                elif name.endswith(".org") and entry.is_file(
                                    follow_symlinks=True
                                ):
                                    if entry.path not in seen_files:
                                        est = entry.stat(follow_symlinks=True)
                                        seen_files.add(entry.path)
                                        results.append(
                                            (entry.path, est.st_mtime_ns, est.st_size)
                                        )
                            except OSError:
                                continue
                except OSError:
                    continue

    return results, scanned_dirs


def load_cache(cache_path: str | None, cfg: dict[str, str]) -> dict[str, list]:
    """Load cache file if valid and matching cfg; return empty dict otherwise."""
    if not cache_path or not os.path.isfile(cache_path):
        return {}
    try:
        with open(cache_path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        if (
            isinstance(data, dict)
            and data.get("version") == CACHE_VERSION
            and data.get("config") == cfg
            and isinstance(data.get("files"), dict)
        ):
            return data["files"]
    except (OSError, ValueError, TypeError):
        pass
    return {}


def save_cache_atomic(
    cache_path: str, cfg: dict[str, str], files_cache: dict[str, list]
) -> None:
    """Atomically write cache JSON via sibling temp file + os.replace."""
    import tempfile

    parent = os.path.dirname(os.path.abspath(cache_path))
    os.makedirs(parent, exist_ok=True)
    payload = {
        "version": CACHE_VERSION,
        "config": cfg,
        "files": files_cache,
    }
    fd, tmp_path = tempfile.mkstemp(
        prefix=".org-fc-cache-", suffix=".tmp", dir=parent
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            json.dump(payload, fh, separators=(",", ":"))
        os.replace(tmp_path, cache_path)
    except Exception:
        try:
            os.unlink(tmp_path)
        except OSError:
            pass
        raise


def build_index(
    paths: list[str], cache_path: str | None, cfg: dict[str, str]
) -> str:
    """Index paths incrementally and return a top-level Elisp list S-expression."""
    cache_files = load_cache(cache_path, cfg)
    cache_existed = bool(cache_path and os.path.isfile(cache_path))
    scanned, scanned_dirs = scan_paths(paths)
    seen_now: set[str] = set()
    dirty = False
    sexps: list[str] = []

    for path, mtime_ns, size in scanned:
        seen_now.add(path)
        entry = cache_files.get(path)
        if (
            isinstance(entry, list)
            and len(entry) == 3
            and entry[0] == mtime_ns
            and entry[1] == size
        ):
            sexp = entry[2]
        else:
            dirty = True
            sexp = parse_org_file_to_sexp(path, cfg)
            cache_files[path] = [mtime_ns, size, sexp]
        if sexp is not None:
            sexps.append(sexp)

    # Prune deleted files only within directories scanned in this invocation so
    # single-file ('buffer) scans never evict cached directory entries.
    if scanned_dirs:
        stale_keys = [
            k
            for k in cache_files
            if k not in seen_now
            and any(k.startswith(prefix) for prefix in scanned_dirs)
        ]
        if stale_keys:
            dirty = True
            for k in stale_keys:
                del cache_files[k]

    if cache_path and (dirty or not cache_existed):
        save_cache_atomic(cache_path, cfg, cache_files)

    if not sexps:
        return "()"
    return "(\n" + "\n".join(sexps) + "\n)"


_FLAG_MAP = MappingProxyType(
    {
        "--fc-tag": "fc_tag",
        "--suspended-tag": "suspended_tag",
        "--algo-property": "algo_property",
        "--type-property": "type_property",
        "--cloze-type-property": "cloze_type_property",
        "--created-property": "created_property",
        "--review-data-drawer": "review_data_drawer",
    }
)


def main(argv: list[str] | None = None) -> int:
    raw_args = sys.argv[1:] if argv is None else argv
    cache_path: str | None = None
    cfg = {
        "fc_tag": "fc",
        "suspended_tag": "suspended",
        "algo_property": "FC_ALGO",
        "type_property": "FC_TYPE",
        "cloze_type_property": "FC_CLOZE_TYPE",
        "created_property": "FC_CREATED",
        "review_data_drawer": "REVIEW_DATA",
    }
    paths: list[str] = []
    i = 0
    n = len(raw_args)
    while i < n:
        arg = raw_args[i]
        if arg == "--":
            paths.extend(raw_args[i + 1 :])
            break
        if arg == "--cache":
            if i + 1 >= n:
                sys.stderr.write("Missing value for --cache\n")
                return 2
            cache_path = raw_args[i + 1]
            i += 2
        elif arg in _FLAG_MAP:
            if i + 1 >= n:
                sys.stderr.write(f"Missing value for {arg}\n")
                return 2
            cfg[_FLAG_MAP[arg]] = raw_args[i + 1]
            i += 2
        else:
            paths.append(arg)
            i += 1

    sys.stdout.write(build_index(paths, cache_path, cfg))
    sys.stdout.write("\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
