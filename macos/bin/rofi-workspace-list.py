#!/usr/bin/python3
"""Format workspace candidates for AeroSpace and bug workspace fzf pickers."""

from __future__ import annotations

import json
import os
import re
import shlex
import stat
import subprocess
import sys
import time

AEROSPACE = "/usr/local/bin/aerospace"
KITTEN = "/Applications/kitty.app/Contents/MacOS/kitten"
KITTY_BUNDLE_ID = "net.kovidgoyal.kitty"
KITTY_RC_PREFIX = "/tmp/kitty-rc"

BUG_WS_RE = re.compile(r"^(?:b|bug-)([0-9]{5,})(?:[-_](.*))?$", re.IGNORECASE)
CACHE_DIR = os.path.expanduser(os.environ.get("XDG_CACHE_HOME", "~/.cache"))
DEFAULT_TITLE_CACHE = os.path.join(CACHE_DIR, "bug-titles.tsv")
DEFAULT_JETSKI_CACHE = os.path.join(CACHE_DIR, "jetski-sessions.json")
JETSKI_CACHE_MAX_AGE_SECS = 25.0

NON_BUG_LABEL_MAX = 48
DISPLAY_ID_WIDTH = 12

STATE_PRIORITY = {
    "none": 0,
    "resting": 1,
    "waiting": 2,
    "active": 3,
}

STATE_BADGES = {
    "active": "\033[1;36m●\033[0m",
    "waiting": "\033[1;33m⚑\033[0m",
    "resting": "\033[32m○\033[0m",
    "none": " ",
}


def run_lines(cmd: list[str]) -> list[str]:
    """Run a command and return its non-empty output lines."""
    proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
    return [line for line in proc.stdout.splitlines() if line.strip()]


def load_bug_titles(title_path: str) -> dict[str, str]:
    """Load bug_id -> summary mappings from a TSV cache file."""
    titles: dict[str, str] = {}
    if not title_path or not os.path.exists(title_path):
        return titles
    with open(title_path, "r", encoding="utf-8", errors="replace") as f:
        for line in f:
            parts = line.rstrip("\r\n").split("\t", 1)
            if len(parts) != 2:
                continue
            bug_id, summary = parts[0].strip(), parts[1].strip()
            if bug_id and summary:
                titles[bug_id] = summary
    return titles


def load_jetski_cache(cache_path: str = DEFAULT_JETSKI_CACHE) -> dict[str, object]:
    """Load cached local/remote jetski-cli status JSON, failing open on errors."""
    if not cache_path or not os.path.exists(cache_path):
        return {}
    try:
        with open(cache_path, "r", encoding="utf-8", errors="replace") as f:
            data = json.load(f)
        return data if isinstance(data, dict) else {}
    except (OSError, json.JSONDecodeError):
        return {}


def fetch_kitty_os_windows(app_pids: set[int]) -> dict[int, dict]:
    """Query `kitten @ ls` for each unique Kitty app PID, keyed by platform_window_id."""
    os_windows_by_wid: dict[int, dict] = {}
    if not app_pids or not os.access(KITTEN, os.X_OK):
        return os_windows_by_wid

    for pid in sorted(app_pids):
        sock_path = f"{KITTY_RC_PREFIX}-{pid}"
        try:
            st = os.stat(sock_path)
        except OSError:
            continue
        if not stat.S_ISSOCK(st.st_mode):
            continue

        try:
            res = subprocess.run(
                [KITTEN, "@", "--to", f"unix:{sock_path}", "ls"],
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                text=True,
                timeout=0.6,
                check=False,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if res.returncode != 0 or not res.stdout.strip():
            continue
        try:
            data = json.loads(res.stdout)
        except json.JSONDecodeError:
            continue
        if not isinstance(data, list):
            continue
        for ow in data:
            if not isinstance(ow, dict):
                continue
            pwid = ow.get("platform_window_id")
            if isinstance(pwid, int):
                os_windows_by_wid[pwid] = ow
    return os_windows_by_wid


def _is_jetski_cmdline(cmdline: list[str]) -> bool:
    if not cmdline:
        return False
    exe_base = os.path.basename(cmdline[0])
    if exe_base in ("jetski", "jetski-cli"):
        return True
    if "--app_data_dir=jetski" in cmdline:
        return True
    if "--app_data_dir" in cmdline:
        idx = cmdline.index("--app_data_dir")
        if idx + 1 < len(cmdline) and cmdline[idx + 1] == "jetski":
            return True
    return False


def _unquote_shell_token(token: str) -> str:
    try:
        parts = shlex.split(token)
        if parts:
            return parts[0]
    except ValueError:
        pass
    return token.strip("'\"")


def extract_shpool_session_from_remote_cmd(remote_cmd: str) -> str:
    """Extract an shpool session name from a remote SSH command string."""
    if not remote_cmd:
        return ""

    # Match `SESSION=<name>;` emitted by shpool-cloudtop.sh dir:<client> mode.
    m_sess = re.search(r"(?:^|[;\s])SESSION=([^\n;]+)", remote_cmd)
    if m_sess:
        raw_val = m_sess.group(1).strip()
        sess = _unquote_shell_token(raw_val)
        if sess and not sess.startswith("$"):
            return sess

    # Match `shpool attach ... <session>`
    m_attach = re.search(r"\bshpool\s+attach\b([^\n;]*)", remote_cmd)
    if not m_attach:
        return ""
    tail = m_attach.group(1)
    for sep in ("&&", "||", "|"):
        if sep in tail:
            tail = tail.split(sep, 1)[0]
    try:
        tokens = shlex.split(tail)
    except ValueError:
        tokens = tail.split()

    opts_with_arg = {"-d", "--dir", "-s", "--socket", "-c", "--config"}
    i = 0
    while i < len(tokens):
        tok = tokens[i]
        if tok in opts_with_arg:
            i += 2
            continue
        if any(tok.startswith(opt + "=") for opt in opts_with_arg):
            i += 1
            continue
        if tok.startswith("-"):
            i += 1
            continue
        return tok
    return ""


def _extract_shpool_from_wrapper_cmdline(cmdline: list[str]) -> str:
    for idx, tok in enumerate(cmdline):
        if os.path.basename(tok) == "shpool-cloudtop.sh":
            args = cmdline[idx + 1 :]
            if not args:
                return ""
            sess = args[0]
            mode = args[1] if len(args) > 1 else ""
            if mode.startswith("dir:"):
                raw_ws = mode[4:]
                if re.fullmatch(r"[0-9]{5,}", raw_ws) and sess == raw_ws:
                    sess = f"b{raw_ws}"
            return sess
    return ""


def extract_pane_target(pane: dict) -> tuple[str | None, object | None]:
    """Identify whether a Kitty pane runs a local jetski PID or remote shpool session."""
    fg = pane.get("foreground_processes") or []
    if isinstance(fg, list):
        for proc in fg:
            if not isinstance(proc, dict):
                continue
            cmdline = proc.get("cmdline") or []
            if not isinstance(cmdline, list) or not cmdline:
                continue
            if _is_jetski_cmdline(cmdline):
                pid = proc.get("pid")
                if isinstance(pid, int):
                    return ("local", pid)

        for proc in fg:
            if not isinstance(proc, dict):
                continue
            cmdline = proc.get("cmdline") or []
            if not isinstance(cmdline, list) or not cmdline:
                continue
            exe_base = os.path.basename(cmdline[0])
            if exe_base in ("ssh", "gnubby-ssh") and len(cmdline) >= 2:
                sess = extract_shpool_session_from_remote_cmd(cmdline[-1])
                if sess:
                    return ("remote", sess)

        for proc in fg:
            if not isinstance(proc, dict):
                continue
            cmdline = proc.get("cmdline") or []
            if isinstance(cmdline, list):
                sess = _extract_shpool_from_wrapper_cmdline(cmdline)
                if sess:
                    return ("remote", sess)

    pane_cmd = pane.get("cmdline") or []
    if isinstance(pane_cmd, list):
        sess = _extract_shpool_from_wrapper_cmdline(pane_cmd)
        if sess:
            return ("remote", sess)
    return (None, None)


def _program_status_to_state(pane: dict) -> str | None:
    ps_list = pane.get("program_status") or []
    if not isinstance(ps_list, list):
        return None
    best: str | None = None
    for item in ps_list:
        if not isinstance(item, dict) or item.get("app") != "jetski":
            continue
        raw = item.get("state")
        if raw == "working":
            mapped = "active"
        elif raw in ("blocked", "error", "done"):
            mapped = "waiting"
        elif raw == "idle":
            mapped = "resting"
        else:
            continue
        if best is None or STATE_PRIORITY[mapped] > STATE_PRIORITY[best]:
            best = mapped
    return best


def merge_pane_state(
    pane: dict,
    cache: dict[str, object],
    now: float | None = None,
) -> str:
    """Resolve a single Kitty pane's jetski state ('active'|'waiting'|'resting'|'none')."""
    now_ts = time.time() if now is None else now
    ps_state = _program_status_to_state(pane)
    kind, target = extract_pane_target(pane)

    cached_state: str | None = None
    if kind == "local" and isinstance(target, int):
        updated_at = float(cache.get("updated_at") or 0.0)
        if 0.0 <= (now_ts - updated_at) <= JETSKI_CACHE_MAX_AGE_SECS:
            local_map = cache.get("local")
            if isinstance(local_map, dict):
                entry = local_map.get(str(target))
                if isinstance(entry, dict) and entry.get("state") in STATE_PRIORITY:
                    cached_state = str(entry["state"])
    elif kind == "remote" and isinstance(target, str):
        remote_ok = bool(cache.get("remote_ok"))
        remote_updated = float(cache.get("remote_updated_at") or 0.0)
        if remote_ok and 0.0 <= (now_ts - remote_updated) <= JETSKI_CACHE_MAX_AGE_SECS:
            remote_map = cache.get("remote")
            if isinstance(remote_map, dict):
                entry = remote_map.get(target)
                if isinstance(entry, dict) and entry.get("state") in STATE_PRIORITY:
                    cached_state = str(entry["state"])

    if cached_state is None:
        if ps_state is not None:
            return ps_state
        return "resting" if kind == "local" else "none"

    if cached_state == "none":
        return "none"

    if cached_state == "active":
        if ps_state == "waiting":
            return "waiting"
        return "active"

    if cached_state == "waiting":
        if ps_state == "active":
            return "active"
        return "waiting"

    # cached_state == "resting"
    if ps_state in ("active", "waiting"):
        return ps_state
    return "resting"


def resolve_workspace_jetski_states(
    win_lines: list[str],
    kitty_os_windows_by_wid: dict[int, dict],
    cache: dict[str, object],
    now: float | None = None,
) -> dict[str, str]:
    """Compute highest-priority jetski state per AeroSpace workspace."""
    ws_states: dict[str, str] = {}
    for line in win_lines:
        ws, wid_str, _app, _pid_str, _bundle_id, title = _parse_win_line(line)
        if not ws or title.startswith("rofi-popup"):
            continue
        try:
            wid = int(wid_str)
        except ValueError:
            continue
        ow = kitty_os_windows_by_wid.get(wid)
        if not ow:
            continue

        for tab in ow.get("tabs") or []:
            if not isinstance(tab, dict):
                continue
            for pane in tab.get("windows") or []:
                if not isinstance(pane, dict):
                    continue
                st = merge_pane_state(pane, cache, now=now)
                prev = ws_states.get(ws, "none")
                if STATE_PRIORITY[st] > STATE_PRIORITY[prev]:
                    ws_states[ws] = st
    return ws_states


def _parse_win_line(line: str) -> tuple[str, str, str, str, str, str]:
    parts = line.split("\t")
    if len(parts) >= 6:
        return parts[0], parts[1], parts[2], parts[3], parts[4], "\t".join(parts[5:])
    if len(parts) >= 4:
        return parts[0], parts[1], parts[2], "", "", "\t".join(parts[3:])
    return "", "", "", "", "", ""


def slug_to_title(slug: str | None) -> str:
    """Convert a hyphen/underscore workspace slug into readable fallback words."""
    if not slug:
        return ""
    return " ".join(part for part in re.split(r"[-_]+", slug) if part).strip()


def truncate_label(label: str, limit: int = NON_BUG_LABEL_MAX) -> str:
    """Truncate overly long window labels while preserving an ellipsis."""
    if len(label) <= limit:
        return label
    return label[: limit - 3] + "..."


def _extract_title_from_windows(bug_id: str, windows: list[tuple[str, str]]) -> str:
    pat = re.compile(rf"^b{re.escape(bug_id)}\s*:\s*(.+)$", re.IGNORECASE)
    for app, title in windows:
        if app != "kitty":
            continue
        m = pat.match(title)
        if m:
            return m.group(1).strip()
    return ""


def _format_bug_windows(bug_id: str, windows: list[tuple[str, str]]) -> list[str]:
    # Skip only the primary `b<id>: ...` kitty window so renamed/extra terminals still show.
    primary_pat = re.compile(rf"^b{re.escape(bug_id)}(?:\s*:.*)?$", re.IGNORECASE)
    strip_id_pat = re.compile(rf"^b{re.escape(bug_id)}\s*:\s*", re.IGNORECASE)
    skipped_primary = False
    extra: list[str] = []

    for app, title in windows:
        if app == "kitty" and not skipped_primary and primary_pat.match(title):
            skipped_primary = True
            continue
        if app == "kitty":
            cleaned = strip_id_pat.sub("", title).strip() if title and title != app else ""
            label = cleaned or app
        else:
            label = f"{app}: {title}" if title and title != app else app
        extra.append(truncate_label(label))
    return extra


def _format_prefix(marker: str, state: str | None) -> str:
    if state is None:
        return marker
    badge = STATE_BADGES.get(state, " ")
    return f"{marker} {badge}"


def _format_bug_workspace_row(
    ws: str,
    bug_id: str,
    slug: str | None,
    marker: str,
    windows: list[tuple[str, str]],
    titles: dict[str, str],
    state: str | None = None,
) -> str:
    display_id = f"b{bug_id}"
    bug_title = (
        titles.get(bug_id, "")
        or _extract_title_from_windows(bug_id, windows)
        or slug_to_title(slug)
    )
    extra = " | ".join(_format_bug_windows(bug_id, windows))

    if not windows:
        summary = f"{bug_title}  (empty)" if bug_title else "(empty)"
    elif bug_title and extra:
        summary = f"{bug_title}  [{extra}]"
    elif bug_title:
        summary = bug_title
    elif extra:
        summary = extra
    else:
        summary = "(empty)"

    prefix = _format_prefix(marker, state)
    return f"{ws}\t{prefix} {display_id:<{DISPLAY_ID_WIDTH}} {summary}"


def _format_standard_workspace_row(
    ws: str,
    marker: str,
    windows: list[tuple[str, str]],
    state: str | None = None,
) -> str:
    labels = [
        truncate_label(f"{app}: {title}" if title and title != app else app)
        for app, title in windows
    ]
    summary = "  |  ".join(labels) if labels else "(empty)"
    prefix = _format_prefix(marker, state)
    return f"{ws}\t{prefix} {ws:<{DISPLAY_ID_WIDTH}} {summary}"


def format_aerospace_workspaces(
    focused: str,
    all_ws: list[str],
    win_lines: list[str],
    titles: dict[str, str],
    ws_states: dict[str, str] | None = None,
) -> list[str]:
    """Build fzf rows (`target\\tdisplay`) for AeroSpace workspace/move pickers."""
    ws_windows: dict[str, list[tuple[str, str]]] = {}
    for line in win_lines:
        ws, _wid, app, _pid, _bundle_id, title = _parse_win_line(line)
        if not ws or title.startswith("rofi-popup"):
            continue
        ws_windows.setdefault(ws, []).append((app, title))

    def sort_key(ws: str) -> tuple[int, int, int, str]:
        occupied = 0 if ws in ws_windows else 1
        is_num = 1 if ws.isdigit() else 0
        num_val = int(ws) if ws.isdigit() else 0
        return (occupied, is_num, num_val, ws.lower())

    rows: list[str] = []
    for ws in sorted(all_ws, key=sort_key):
        marker = "*" if ws == focused else " "
        state = None if ws_states is None else ws_states.get(ws, "none")
        windows = ws_windows.get(ws, [])
        m = BUG_WS_RE.match(ws)
        if m:
            rows.append(
                _format_bug_workspace_row(
                    ws, m.group(1), m.group(2), marker, windows, titles, state=state
                )
            )
        else:
            rows.append(_format_standard_workspace_row(ws, marker, windows, state=state))
    return rows


def format_bug_workspaces(ws_lines: list[str], titles: dict[str, str]) -> list[str]:
    """Build deduplicated fzf rows (`target\\tdisplay`) for the bug workspace picker."""
    slug_fallbacks: dict[str, str] = {}
    parsed: list[str] = []
    for raw in ws_lines:
        ws = raw.strip()
        if not ws:
            continue
        parsed.append(ws)
        m = BUG_WS_RE.match(ws)
        if m and m.group(2) and m.group(1) not in slug_fallbacks:
            slug_fallbacks[m.group(1)] = slug_to_title(m.group(2))

    seen: set[str] = set()
    rows: list[str] = []
    for ws in parsed:
        m = BUG_WS_RE.match(ws)
        if not m:
            if ws in seen:
                continue
            seen.add(ws)
            rows.append(f"{ws}\t{ws}")
            continue

        bug_id = m.group(1)
        canonical = f"b{bug_id}"
        if canonical in seen:
            continue
        seen.add(canonical)

        target = ws if ws.lower().startswith("bug-") else canonical
        title = titles.get(bug_id, "") or slug_fallbacks.get(bug_id, "")
        if title:
            rows.append(f"{target}\t{canonical:<{DISPLAY_ID_WIDTH}} {title}")
        else:
            rows.append(f"{target}\t{canonical}")
    return rows


def main(argv: list[str]) -> int:
    """CLI entry point supporting `aerospace` and `bug` candidate modes."""
    if len(argv) < 2:
        sys.stderr.write("Usage: rofi-workspace-list.py <aerospace|bug> [args...]\n")
        return 1

    mode = argv[1]
    if mode == "aerospace":
        title_path = argv[2] if len(argv) >= 3 else DEFAULT_TITLE_CACHE
        focused_list = run_lines([AEROSPACE, "list-workspaces", "--focused"])
        focused = focused_list[0] if focused_list else ""
        all_ws = run_lines([AEROSPACE, "list-workspaces", "--all"])
        win_lines = run_lines([
            AEROSPACE,
            "list-windows",
            "--all",
            "--format",
            "%{workspace}\t%{window-id}\t%{app-name}\t%{app-pid}\t%{app-bundle-id}\t%{window-title}",
        ])

        kitty_pids: set[int] = set()
        for line in win_lines:
            _ws, _wid, app, pid_str, bundle_id, title = _parse_win_line(line)
            if title.startswith("rofi-popup"):
                continue
            if bundle_id == KITTY_BUNDLE_ID or app == "kitty":
                try:
                    kitty_pids.add(int(pid_str))
                except ValueError:
                    pass

        kitty_windows = fetch_kitty_os_windows(kitty_pids)
        jetski_cache = load_jetski_cache()
        ws_states = resolve_workspace_jetski_states(win_lines, kitty_windows, jetski_cache)

        titles = load_bug_titles(title_path)
        for row in format_aerospace_workspaces(
            focused, all_ws, win_lines, titles, ws_states=ws_states
        ):
            print(row)
        return 0

    if mode == "bug":
        if len(argv) < 3:
            sys.stderr.write("Usage: rofi-workspace-list.py bug <ws_cache> [title_cache]\n")
            return 1
        ws_path = argv[2]
        title_path = argv[3] if len(argv) >= 4 else DEFAULT_TITLE_CACHE
        ws_lines: list[str] = []
        if os.path.exists(ws_path):
            with open(ws_path, "r", encoding="utf-8", errors="replace") as f:
                ws_lines = f.read().splitlines()
        titles = load_bug_titles(title_path)
        for row in format_bug_workspaces(ws_lines, titles):
            print(row)
        return 0

    sys.stderr.write(f"Unknown mode: {mode}\n")
    return 1


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
