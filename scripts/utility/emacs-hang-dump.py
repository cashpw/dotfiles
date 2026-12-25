#!/usr/bin/env python3
"""Cross-platform Emacs hang capture CLI, read-only inspector, and passive watchdog.

Supports macOS (Apple-signed /usr/bin/python3 3.9+, /usr/bin/sample, lsof,
ioreg, osascript) and Linux/Fedora (systemd --user, /proc, eu-stack/gstack/gdb,
notify-send) using the Python standard library only.

Safety contract:
- `--status` and `--inspect` are strictly read-only: zero signals, zero writes.
- `--watchdog` is strictly passive and silent when healthy: it NEVER sends
  SIGUSR2 or `(top-level)`.
- Default (`--passive`) captures native stacks, open files, metadata, and
  `summary.txt` without interrupting Emacs.
- `--lisp` (manual) runs passive capture first, arms `.req-<pid>.json`, and
  sends SIGUSR2 so `cashpw-hang-debug` writes a hook-free Lisp dump and resumes.
- `--recover` (manual) runs `--lisp` with `mode="unwind"` to invoke `(top-level)`
  after dumping.
"""

from __future__ import annotations

import argparse
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
import datetime
from enum import Enum
import fcntl
import json
import os
import platform
import plistlib
import re
import shutil
import signal
import stat
import subprocess
import sys
import time
from typing import Any, Optional

DEFAULT_SAMPLE_SECONDS = 3
DEFAULT_PROBE_TIMEOUT = 3.0
DEFAULT_PROBE_INTERVAL = 20.0
DEFAULT_GUI_PRECHECK_INTERVAL = 1.0
DEFAULT_CPU_THRESHOLD = 80.0
DEFAULT_SLEEP_JUMP_SECONDS = 5.0
DEFAULT_COOLDOWN_SECONDS = 900.0
DEFAULT_MAX_BUNDLES = 20
DEFAULT_MAX_TOTAL_BYTES = 50 * 1024 * 1024
DEFAULT_LISP_WAIT_SECONDS = 5.0
DEFAULT_LSOF_TIMEOUT = 10.0
DEFAULT_LINUX_STACK_TIMEOUT = 20.0
SUMMARY_MAX_LINES = 55
STATUS_MAX_LINES = 35
STATUS_MAX_BUNDLES = 10
CRASH_LOOKBACK_SECONDS = 7 * 86400

_EMACS_BASENAME_RE = re.compile(r"^(?:emacs(?:-nox|-[0-9].*)?|Emacs(?:-.*)?)$")
_ELN_SYMBOL_RE = re.compile(r"^F([0-9a-fA-F]{2,})_.*$")
_ELN_HASH_RE = re.compile(r"(?:-[0-9a-fA-F]{8,}){1,2}\.eln$")
_SAMPLE_THREAD_RE = re.compile(r"^\s{4}(\d+)\s+(Thread_\S+.*)$")
_SAMPLE_FRAME_RE = re.compile(r"^([ +!:|]+)(\d+)\s+(.*)$")
_EUSTACK_TID_RE = re.compile(r"^TID\s+(\d+):")
_EUSTACK_FRAME_PREFIX_RE = re.compile(r"^#\d+\s+(?:0x[0-9a-fA-F]+\s+)?")
_GDB_THREAD_RE = re.compile(r"^Thread\s+(\d+)\s+\(.*?\bLWP\s+(\d+)\)")
_GDB_FRAME_RE = re.compile(r"^#\d+\s+(?:0x[0-9a-fA-F]+\s+in\s+)?([^\s(]+)(.*)$")
_GDB_FROM_RE = re.compile(r"\bfrom\s+(\S+)")
_GDB_AT_RE = re.compile(r"\bat\s+(\S+)")
_RSS_KB_RE = re.compile(r"^(\d+)\s*(?:kB|KB)?$")
_PTRACE_SCOPE_RE = re.compile(r"kernel\.yama\.ptrace_scope\s*=\s*(\S+)")
_LISP_FRAME_IDX_RE = re.compile(r"^\*?\d+:\s*")
_BUNDLE_NAME_RE = re.compile(r"^(\d{8}-\d{6})-(\d+)-(.+)$")
_BYTECODE_HINT_NOTE = (
    "  Note: native stack hit bytecode/interpreted loop; "
    "Lisp names require opt-in --lisp"
)
_IDLE_THREAD_MARKERS = frozenset({
    "gmain",
    "start_wqthread",
    "_pthread_wqthread",
    "__workq_kernreturn",
    "__select",
    "kevent",
    "kevent64",
    "mach_msg",
    "mach_msg2_trap",
    "__psynch_cvwait",
    "poll",
    "__GI___poll",
    "ppoll",
    "futex",
    "epoll_wait",
})
_C_BOILERPLATE_EXACT = frozenset({
    "start",
    "main",
    "Frecursive_edit",
    "recursive_edit_1",
    "Ffuncall",
    "funcall_subr",
    "funcall_general",
    "funcall_lambda",
    "apply1",
    "Fapply",
    "internal_catch",
    "Feval",
    "Flet",
    "FletX",
    "Fwhile",
    "Fprogn",
    "Fif",
    "Fcond",
    "Fsave_excursion",
    "Fsave_current_buffer",
    "read_key_sequence",
    "read_char",
    "wait_reading_process_output",
    "read_process_output",
    "thread_start",
    "_pthread_start",
    "__libc_start_main",
    "_start",
    "__libc_start_call_main",
})
_C_DISPATCH_INTERP = frozenset({"exec_byte_code", "eval_sub"})
_SERVER_FILTER_WRAPPERS = frozenset({
    "server-process-filter",
    "server--process-filter-all-pending",
    "server--process-filter-1",
    "server-execute-continuation",
    "server-execute",
})
_REJECTED_FLAGS = frozenset({
    "--batch",
    "-batch",
    "--script",
    "-script",
    "-Q",
    "--quick",
    "-quick",
    "-no-comp-spawn",
    "--no-comp-spawn",
})
_DAEMON_ARG_RE = re.compile(r"^--?(?:bg-|fg-)?daemon(?:=(.*))?$")
_PIPE_FD_DAEMON_RE = re.compile(r"^(?:\\012|\n)[0-9]+,[0-9]+(?:\\012|\n)?$")
_SS_PID_RE = re.compile(r"pid=(\d+)")
_CPU_TIME_RE = re.compile(
    r"^(?:(?P<days>\d+)-)?(?:(?P<hours>\d+):)?(?P<mins>\d+):(?P<secs>\d+(?:\.\d+)?)$"
)
_MACOS_EMACSCLIENT_PATHS = (
    "/Applications/Emacs.app/Contents/MacOS/bin/emacsclient",
    "/usr/local/bin/emacsclient",
    "/opt/homebrew/bin/emacsclient",
    "/usr/bin/emacsclient",
)
_LINUX_EMACSCLIENT_PATHS = (
    "/usr/bin/emacsclient",
    "/usr/local/bin/emacsclient",
)


class ProbeOutcome(Enum):
    HEALTHY = "healthy"
    NO_SOCKET = "no-socket"
    TIMEOUT = "timeout"
    ERROR = "error"


class WatchdogAction(Enum):
    NOOP = "noop"
    CAPTURE = "capture"


@dataclass(frozen=True)
class ProcessInfo:
    pid: int
    ppid: int
    uid: int
    cpu_seconds: float
    args: str


@dataclass(frozen=True)
class TargetEmacs:
    pid: int
    socket_path: Optional[str]
    args: str


@dataclass(frozen=True)
class WatchdogDecision:
    action: WatchdogAction
    reason: str
    hang_class: Optional[str] = None
    cpu_pct: Optional[float] = None


@dataclass(frozen=True)
class Clock:
    wall: Callable[[], float]
    monotonic: Callable[[], float]
    sleep: Callable[[float], None]


# ---------------------------------------------------------------------------
# Pure parsing and policy core
# ---------------------------------------------------------------------------


def parse_ps_cpu_time(text: str) -> Optional[float]:
    """Parses BSD/POSIX `ps -o time=` format `[[D-]HH:]MM:SS[.cc]` into seconds."""
    m = _CPU_TIME_RE.match(text.strip())
    if not m:
        return None
    days = int(m.group("days")) if m.group("days") else 0
    hours = int(m.group("hours")) if m.group("hours") else 0
    mins = int(m.group("mins"))
    secs = float(m.group("secs"))
    return days * 86400.0 + hours * 3600.0 + mins * 60.0 + secs


def parse_proc_stat_cpu_seconds(stat_text: str, clk_tck: int) -> Optional[float]:
    """Parses Linux `/proc/<pid>/stat` utime+stime (fields 14+15) into seconds."""
    if clk_tck <= 0:
        return None
    rparen = stat_text.rfind(")")
    if rparen == -1:
        return None
    rest = stat_text[rparen + 1 :].split()
    # After `)`, rest[0] is field 3 (state), so utime (14) is 11 and stime (15) is 12.
    if len(rest) <= 12:
        return None
    try:
        utime = int(rest[11])
        stime = int(rest[12])
    except ValueError:
        return None
    return (utime + stime) / float(clk_tck)


def compute_cpu_percent(
    cpu_t1: Optional[float],
    cpu_t2: Optional[float],
    mono_t1: float,
    mono_t2: float,
) -> Optional[float]:
    """Computes instantaneous CPU utilization percentage from monotonic CPU deltas."""
    if cpu_t1 is None or cpu_t2 is None:
        return None
    dt = mono_t2 - mono_t1
    if dt <= 0.0:
        return None
    return 100.0 * max(0.0, cpu_t2 - cpu_t1) / dt


def detect_sleep_jump(
    wall_t1: float,
    wall_t2: float,
    mono_t1: float,
    mono_t2: float,
    threshold: float = DEFAULT_SLEEP_JUMP_SECONDS,
) -> bool:
    """Returns True when wall clock diverged from monotonic clock (host slept)."""
    wall_dt = wall_t2 - wall_t1
    mono_dt = mono_t2 - mono_t1
    return abs(wall_dt - mono_dt) > threshold


def is_candidate_emacs_process(args: str) -> bool:
    """Returns True if command-line args represent an eligible interactive/daemon Emacs."""
    tokens = args.strip().split()
    if not tokens:
        return False
    basename = os.path.basename(tokens[0])
    if not _EMACS_BASENAME_RE.match(basename):
        return False
    for tok in tokens[1:]:
        if tok in _REJECTED_FLAGS:
            return False
        m = _DAEMON_ARG_RE.match(tok)
        if m and m.group(1) is not None:
            daemon_name = m.group(1)
            if (
                daemon_name not in ("", "server")
                and not _PIPE_FD_DAEMON_RE.match(daemon_name)
            ):
                return False
    return True


def parse_ps_table(ps_output: str) -> list[ProcessInfo]:
    """Parses `ps -axww -o pid=,ppid=,uid=,time=,args=` output."""
    procs: list[ProcessInfo] = []
    for raw_line in ps_output.splitlines():
        line = raw_line.strip()
        if not line:
            continue
        parts = line.split(None, 4)
        if len(parts) < 5:
            continue
        try:
            pid = int(parts[0])
            ppid = int(parts[1])
            uid = int(parts[2])
        except ValueError:
            continue
        cpu_secs = parse_ps_cpu_time(parts[3])
        if cpu_secs is None:
            continue
        procs.append(
            ProcessInfo(
                pid=pid, ppid=ppid, uid=uid, cpu_seconds=cpu_secs, args=parts[4]
            )
        )
    return procs


def select_fallback_gui_emacs(
    procs: Sequence[ProcessInfo], uid: int
) -> Optional[ProcessInfo]:
    """Selects a candidate non-batch Emacs owned by uid when no server socket exists."""
    candidates = [
        p for p in procs if p.uid == uid and is_candidate_emacs_process(p.args)
    ]
    if not candidates:
        return None
    # Prefer top-level processes (PPID 1) and lowest PID deterministically.
    candidates.sort(key=lambda p: (0 if p.ppid == 1 else 1, p.pid))
    return candidates[0]


def parse_lsof_unix_socket_owners(lsof_f_output: str) -> dict[str, int]:
    """Parses `lsof -n -P -U -a -u <uid> -F pn` into `{socket_path: pid}`."""
    owners: dict[str, int] = {}
    current_pid: Optional[int] = None
    for line in lsof_f_output.splitlines():
        if not line:
            continue
        tag, val = line[0], line[1:]
        if tag == "p":
            try:
                current_pid = int(val)
            except ValueError:
                current_pid = None
        elif tag == "n" and current_pid is not None and val.startswith("/"):
            # Strip trailing type markers (for example " type=STREAM") if present.
            path = val.split(" ", 1)[0]
            owners.setdefault(path, current_pid)
    return owners


def parse_lsof_pid_sockets(lsof_f_output: str) -> list[str]:
    """Parses `lsof -n -P -p <pid> -a -U -F n` returning absolute Unix socket paths."""
    sockets: list[str] = []
    seen: set[str] = set()
    for line in lsof_f_output.splitlines():
        if len(line) > 1 and line[0] == "n" and line[1] == "/":
            path = line[1:].split(" ", 1)[0]
            if path not in seen:
                seen.add(path)
                sockets.append(path)
    return sockets


def parse_ss_socket_owner(ss_output: str, target_socket: str) -> Optional[int]:
    """Parses `ss -xlpH` output to find the owning PID of target_socket."""
    target_real = os.path.realpath(target_socket)
    for line in ss_output.splitlines():
        if target_socket not in line and target_real not in line:
            continue
        m = _SS_PID_RE.search(line)
        if m:
            return int(m.group(1))
    return None


def parse_macos_screen_locked(plist_bytes: bytes, uid: int) -> bool:
    """Returns True if macOS `ioreg -n Root -d1 -a` indicates the screen is locked."""
    if not plist_bytes.strip():
        return False
    try:
        data = plistlib.loads(plist_bytes)
    except Exception:
        return False
    if not isinstance(data, dict):
        return False
    users = data.get("IOConsoleUsers")
    if not isinstance(users, list) or not users:
        return True
    matching = [
        u
        for u in users
        if isinstance(u, dict) and u.get("kCGSSessionUserIDKey") == uid
    ]
    entries = matching if matching else [u for u in users if isinstance(u, dict)]
    if not entries:
        return True
    for entry in entries:
        if bool(entry.get("CGSSessionScreenIsLocked", False)):
            return True
        if "kCGSSessionOnConsoleKey" in entry and not bool(
            entry.get("kCGSSessionOnConsoleKey")
        ):
            return True
    return False


def cooldown_active(
    cooldown_map: Mapping[str, float],
    pid: int,
    now: float,
    cooldown_seconds: float = DEFAULT_COOLDOWN_SECONDS,
) -> bool:
    """Returns True if PID was automatically captured within cooldown_seconds."""
    last = cooldown_map.get(str(pid))
    if not isinstance(last, (int, float)):
        return False
    elapsed = now - float(last)
    return 0.0 <= elapsed < cooldown_seconds


def evaluate_watchdog(
    target: TargetEmacs,
    *,
    clock: Clock,
    probe_socket: Callable[[str], ProbeOutcome],
    read_cpu_time: Callable[[int], Optional[float]],
    pid_alive: Callable[[int], bool],
    probe_interval: float = DEFAULT_PROBE_INTERVAL,
    gui_precheck_interval: float = DEFAULT_GUI_PRECHECK_INTERVAL,
    cpu_threshold: float = DEFAULT_CPU_THRESHOLD,
    sleep_jump_seconds: float = DEFAULT_SLEEP_JUMP_SECONDS,
) -> WatchdogDecision:
    """Runs the passive 3-probe (or 2-sample GUI fallback) confirmation state machine."""
    if target.socket_path is not None:
        outcome1 = probe_socket(target.socket_path)
        if outcome1 is ProbeOutcome.HEALTHY:
            return WatchdogDecision(WatchdogAction.NOOP, "healthy")
        if outcome1 is ProbeOutcome.NO_SOCKET:
            return WatchdogDecision(WatchdogAction.NOOP, "stale-socket")
        if outcome1 is not ProbeOutcome.TIMEOUT:
            return WatchdogDecision(WatchdogAction.NOOP, f"probe-error:{outcome1.value}")

        wall_start = clock.wall()
        mono_start = clock.monotonic()
        cpu_start = read_cpu_time(target.pid)

        prev_wall, prev_mono = wall_start, mono_start
        for probe_idx in (2, 3):
            clock.sleep(probe_interval)
            cur_wall, cur_mono = clock.wall(), clock.monotonic()
            if detect_sleep_jump(
                prev_wall, cur_wall, prev_mono, cur_mono, sleep_jump_seconds
            ):
                return WatchdogDecision(WatchdogAction.NOOP, "sleep-jump")
            if not pid_alive(target.pid):
                return WatchdogDecision(WatchdogAction.NOOP, "pid-exited")
            outcome = probe_socket(target.socket_path)
            if outcome is ProbeOutcome.HEALTHY:
                return WatchdogDecision(
                    WatchdogAction.NOOP, f"recovered-probe-{probe_idx}"
                )
            if outcome is ProbeOutcome.NO_SOCKET:
                return WatchdogDecision(WatchdogAction.NOOP, "socket-gone")
            if outcome is not ProbeOutcome.TIMEOUT:
                return WatchdogDecision(
                    WatchdogAction.NOOP, f"probe-{probe_idx}-error:{outcome.value}"
                )
            prev_wall, prev_mono = cur_wall, cur_mono

        wall_end = clock.wall()
        mono_end = clock.monotonic()
        if detect_sleep_jump(
            wall_start, wall_end, mono_start, mono_end, sleep_jump_seconds
        ):
            return WatchdogDecision(WatchdogAction.NOOP, "sleep-jump")
        cpu_end = read_cpu_time(target.pid)
        cpu_pct = compute_cpu_percent(cpu_start, cpu_end, mono_start, mono_end)
        hang_class = (
            "cpu-spin"
            if (cpu_pct is not None and cpu_pct >= cpu_threshold)
            else "blocked-io"
        )
        return WatchdogDecision(
            action=WatchdogAction.CAPTURE,
            reason=f"watchdog-{hang_class}",
            hang_class=hang_class,
            cpu_pct=cpu_pct,
        )

    # Non-server GUI Emacs fallback: short 1s precheck to stay idle-cheap,
    # followed by sustained 2-sample confirmation over 40s (2 x 20s).
    pre_wall1, pre_mono1 = clock.wall(), clock.monotonic()
    pre_cpu1 = read_cpu_time(target.pid)
    clock.sleep(gui_precheck_interval)
    pre_wall2, pre_mono2 = clock.wall(), clock.monotonic()
    if detect_sleep_jump(
        pre_wall1, pre_wall2, pre_mono1, pre_mono2, sleep_jump_seconds
    ):
        return WatchdogDecision(WatchdogAction.NOOP, "sleep-jump")
    if not pid_alive(target.pid):
        return WatchdogDecision(WatchdogAction.NOOP, "pid-exited")
    pre_cpu2 = read_cpu_time(target.pid)
    pre_pct = compute_cpu_percent(pre_cpu1, pre_cpu2, pre_mono1, pre_mono2)
    if pre_pct is None or pre_pct < cpu_threshold:
        return WatchdogDecision(
            WatchdogAction.NOOP, "gui-idle", cpu_pct=pre_pct
        )

    # Sustained 40s confirmation across two 20s legs.
    wall_start, mono_start, cpu_start = pre_wall2, pre_mono2, pre_cpu2
    prev_wall, prev_mono, prev_cpu = wall_start, mono_start, cpu_start
    for step in (1, 2):
        clock.sleep(probe_interval)
        cur_wall, cur_mono = clock.wall(), clock.monotonic()
        if detect_sleep_jump(
            prev_wall, cur_wall, prev_mono, cur_mono, sleep_jump_seconds
        ):
            return WatchdogDecision(WatchdogAction.NOOP, "sleep-jump")
        if not pid_alive(target.pid):
            return WatchdogDecision(WatchdogAction.NOOP, "pid-exited")
        cur_cpu = read_cpu_time(target.pid)
        leg_pct = compute_cpu_percent(prev_cpu, cur_cpu, prev_mono, cur_mono)
        if leg_pct is None or leg_pct < cpu_threshold:
            return WatchdogDecision(
                WatchdogAction.NOOP, f"gui-recovered-step-{step}", cpu_pct=leg_pct
            )
        prev_wall, prev_mono, prev_cpu = cur_wall, cur_mono, cur_cpu

    total_pct = compute_cpu_percent(cpu_start, prev_cpu, mono_start, prev_mono)
    if total_pct is None or total_pct < cpu_threshold:
        return WatchdogDecision(
            WatchdogAction.NOOP, "gui-below-threshold", cpu_pct=total_pct
        )
    return WatchdogDecision(
        action=WatchdogAction.CAPTURE,
        reason="watchdog-cpu-spin",
        hang_class="cpu-spin",
        cpu_pct=total_pct,
    )


def select_bundles_to_prune(
    bundles: Sequence[tuple[str, int]],
    *,
    keep_name: Optional[str] = None,
    max_bundles: int = DEFAULT_MAX_BUNDLES,
    max_bytes: int = DEFAULT_MAX_TOTAL_BYTES,
) -> list[str]:
    """Given `(bundle_name, size_bytes)` sorted oldest-first, returns names to delete."""
    remaining = list(bundles)
    total_bytes = sum(size for _, size in remaining)
    to_delete: list[str] = []
    idx = 0
    while idx < len(remaining) and (
        len(remaining) - len(to_delete) > max_bundles or total_bytes > max_bytes
    ):
        name, size = remaining[idx]
        idx += 1
        if keep_name is not None and name == keep_name:
            continue
        to_delete.append(name)
        total_bytes -= size
    return to_delete


# ---------------------------------------------------------------------------
# Pure summary, .eln demangling, and --status formatting core
# ---------------------------------------------------------------------------


def demangle_eln_symbol(symbol: str) -> str:
    """Decodes Emacs native-comp `F<even-hex>_...` frame names back to Lisp symbols."""
    cleaned = symbol.strip()
    m = _ELN_SYMBOL_RE.match(cleaned)
    if not m:
        return symbol
    hex_part = m.group(1)
    if len(hex_part) % 2 != 0:
        return symbol
    try:
        raw = bytes.fromhex(hex_part)
    except ValueError:
        return symbol
    if not raw or not all(0x21 <= b <= 0x7E for b in raw):
        return symbol
    return raw.decode("ascii")


def shorten_image_name(image: str) -> str:
    """Normalizes shared-library and native-compiled `.eln` image names."""
    base = os.path.basename(image.strip())
    if base.endswith(".eln"):
        if base.startswith("freefn-"):
            return "freefn.eln"
        return _ELN_HASH_RE.sub(".eln", base)
    return base or "unknown"


def _truncate_line(text: str, max_chars: int) -> str:
    clean = " ".join(text.split())
    if len(clean) <= max_chars:
        return clean
    return clean[: max(1, max_chars - 3)] + "..."


def format_age(seconds: float) -> str:
    """Formats a non-negative age in seconds as a compact human duration."""
    if seconds < 0:
        return "0s ago"
    whole = int(seconds)
    if whole < 60:
        return f"{whole}s ago"
    if whole < 3600:
        return f"{whole // 60}m ago"
    if whole < 86400:
        return f"{whole // 3600}h ago"
    return f"{whole // 86400}d ago"


def format_rss_mib(rss_raw: str) -> str:
    """Formats `rss_kb` or Linux `VmRSS` strings as MiB when parseable."""
    text = rss_raw.strip()
    if not text or text == "unknown":
        return "unknown"
    m = _RSS_KB_RE.match(text)
    if not m:
        return text
    kb = int(m.group(1))
    return f"{kb / 1024.0:.0f} MiB"


def _format_capped_lines(lines: Sequence[str], max_lines: int, kind: str) -> str:
    if len(lines) > max_lines:
        lines = list(lines[: max_lines - 1]) + [
            f"... (truncated to {max_lines}-line {kind} cap)"
        ]
    return "\n".join(lines) + "\n"


def parse_meta_text(text: str) -> dict[str, str]:
    """Parses `key: value` lines from `meta.txt`."""
    meta: dict[str, str] = {}
    for raw in text.splitlines():
        if ": " not in raw:
            continue
        key, val = raw.split(": ", 1)
        meta[key.strip()] = val.strip()
    return meta


def _is_c_boilerplate(sym: str) -> bool:
    return sym in _C_BOILERPLATE_EXACT or sym.startswith(
        ("command_loop", "internal_condition_case")
    )


def _is_server_eln_frame(sym: str, img: str) -> bool:
    return img == "server.eln" or sym.startswith("server-")


def _collapse_server_eln_frames(frames: Sequence[Any]) -> list[Any]:
    has_eval_and_print = any(item[0] == "server-eval-and-print" for item in frames)
    return [
        item
        for item in frames
        if not (
            (has_eval_and_print and item[0] in _SERVER_FILTER_WRAPPERS)
            or (
                not has_eval_and_print
                and item[0].startswith("server--process-filter")
            )
        )
    ]


def _parse_sample_frame_rest(rest: str) -> tuple[str, str]:
    """Splits a macOS `sample` frame body on `  (in `, tolerating `[0x...,...]` leaves."""
    if "  (in " in rest:
        left, right = rest.split("  (in ", 1)
        image = right.split(")", 1)[0].strip()
    elif " (in " in rest:
        left, right = rest.split(" (in ", 1)
        image = right.split(")", 1)[0].strip()
    else:
        left = rest.split("[", 1)[0]
        image = "unknown"
    raw_sym = left.strip() or "???"
    return demangle_eln_symbol(raw_sym), shorten_image_name(image)


def _thread_looks_idle(header: str, frame_lines: Sequence[str]) -> bool:
    return any(
        marker in line
        for line in (header, *frame_lines[-3:])
        for marker in _IDLE_THREAD_MARKERS
    )


def parse_macos_sample(text: str) -> dict[str, Any]:
    """Parses macOS `/usr/bin/sample` `Call graph:` for the main thread only."""
    lines = text.splitlines()
    in_call_graph = False
    threads: list[tuple[str, int, list[str]]] = []
    cur_header: Optional[str] = None
    cur_samples = 0
    cur_frames: list[str] = []

    for line in lines:
        if not in_call_graph:
            if line.strip() == "Call graph:":
                in_call_graph = True
            continue
        stripped = line.strip()
        if (
            stripped.startswith("Total number in stack")
            or stripped.startswith("Sort by top of stack")
            or stripped.startswith("Binary Images:")
        ):
            break
        m_thread = _SAMPLE_THREAD_RE.match(line)
        if m_thread:
            if cur_header is not None:
                threads.append((cur_header, cur_samples, cur_frames))
            cur_samples = int(m_thread.group(1))
            cur_header = m_thread.group(2).strip()
            cur_frames = []
            continue
        if cur_header is not None and stripped:
            cur_frames.append(line)

    if cur_header is not None:
        threads.append((cur_header, cur_samples, cur_frames))

    if not threads:
        return {
            "kind": "macos-sample",
            "total_samples": 0,
            "omitted_bg_threads": 0,
            "omitted_idle_threads": 0,
            "hot_eln": [],
            "hot_c": [],
            "leaves": [],
            "bytecode_hint": False,
            "bytecode_pct": 0.0,
        }

    main_idx = 0
    for idx, (hdr, _cnt, _flines) in enumerate(threads):
        if "com.apple.main-thread" in hdr:
            main_idx = idx
            break

    _main_hdr, total_samples, main_lines = threads[main_idx]
    bg_threads = [t for idx, t in enumerate(threads) if idx != main_idx]
    omitted_idle = sum(1 for hdr, _cnt, flines in bg_threads if _thread_looks_idle(hdr, flines))

    # Active stack entries: [depth, sym, img, count, children_sum]
    stack: list[list[Any]] = []
    inclusive: dict[tuple[str, str], int] = {}
    self_counts: dict[tuple[str, str], int] = {}

    def _pop_one() -> None:
        node = stack.pop()
        rem = max(0, int(node[3]) - int(node[4]))
        if rem > 0:
            key = (node[1], node[2])
            self_counts[key] = self_counts.get(key, 0) + rem

    for fline in main_lines:
        m_frame = _SAMPLE_FRAME_RE.match(fline)
        if not m_frame:
            continue
        depth = len(m_frame.group(1))
        count = int(m_frame.group(2))
        sym, img = _parse_sample_frame_rest(m_frame.group(3))

        while stack and stack[-1][0] >= depth:
            _pop_one()

        if stack:
            stack[-1][4] += count

        key = (sym, img)
        if not any(node[1] == sym and node[2] == img for node in stack):
            inclusive[key] = inclusive.get(key, 0) + count

        stack.append([depth, sym, img, count, 0])

    while stack:
        _pop_one()

    denom = float(total_samples) if total_samples > 0 else 1.0
    raw_eln = [
        (sym, img, cnt)
        for (sym, img), cnt in inclusive.items()
        if img.endswith(".eln")
    ]
    raw_eln.sort(key=lambda item: -item[2])
    hot_eln = _collapse_server_eln_frames(raw_eln)

    non_server_eln_above_5 = any(
        (100.0 * cnt / denom) > 5.0
        for sym, img, cnt in hot_eln
        if not _is_server_eln_frame(sym, img)
    )
    interp_counts = [
        cnt for (sym, _img), cnt in inclusive.items() if sym in _C_DISPATCH_INTERP
    ]
    bytecode_pct = (100.0 * max(interp_counts) / denom) if interp_counts else 0.0
    bytecode_hint = bytecode_pct > 25.0 and not non_server_eln_above_5

    hot_c = [
        (sym, img, cnt)
        for (sym, img), cnt in inclusive.items()
        if not img.endswith(".eln")
        and not _is_c_boilerplate(sym)
        and (bytecode_hint or sym not in _C_DISPATCH_INTERP)
    ]
    hot_c.sort(key=lambda item: -item[2])

    leaves = [(sym, img, cnt) for (sym, img), cnt in self_counts.items() if cnt > 0]
    leaves.sort(key=lambda item: -item[2])

    return {
        "kind": "macos-sample",
        "total_samples": total_samples,
        "omitted_bg_threads": len(bg_threads),
        "omitted_idle_threads": omitted_idle,
        "hot_eln": hot_eln[:6],
        "hot_c": hot_c[:4],
        "leaves": leaves[:4],
        "bytecode_hint": bytecode_hint,
        "bytecode_pct": bytecode_pct,
    }


def _parse_eustack_threads(lines: Sequence[str]) -> list[tuple[Optional[int], list[tuple[str, str]]]]:
    threads: list[tuple[Optional[int], list[tuple[str, str]]]] = []
    cur_tid: Optional[int] = None
    cur_frames: list[tuple[str, str]] = []
    for line in lines:
        stripped = line.strip()
        m_tid = _EUSTACK_TID_RE.match(stripped)
        if m_tid:
            if cur_tid is not None:
                threads.append((cur_tid, cur_frames))
            cur_tid = int(m_tid.group(1))
            cur_frames = []
            continue
        if cur_tid is None or not stripped.startswith("#"):
            continue
        body = _EUSTACK_FRAME_PREFIX_RE.sub("", stripped)
        if " - " in body:
            left, right = body.rsplit(" - ", 1)
            image = shorten_image_name(right)
        elif body.startswith("- "):
            left = ""
            image = shorten_image_name(body[2:])
        else:
            left = body
            image = "unknown"
        raw_sym = left.split(" + ", 1)[0].strip() or "???"
        cur_frames.append((demangle_eln_symbol(raw_sym), image))
    if cur_tid is not None:
        threads.append((cur_tid, cur_frames))
    return threads


def _parse_gdb_threads(lines: Sequence[str]) -> list[tuple[Optional[int], list[tuple[str, str]]]]:
    # Fold wrapped gdb argument/source lines onto the owning `#N` line first.
    joined: list[str] = []
    for line in lines:
        stripped = line.strip()
        if not stripped:
            continue
        if (
            stripped.startswith("Thread ")
            or stripped.startswith("#")
            or stripped.startswith("===")
            or stripped.startswith("---")
        ):
            joined.append(stripped)
        elif joined and joined[-1].startswith("#"):
            joined[-1] = f"{joined[-1]} {stripped}"

    threads: list[tuple[Optional[int], list[tuple[str, str]]]] = []
    cur_tid: Optional[int] = None
    cur_frames: list[tuple[str, str]] = []
    for line in joined:
        m_thr = _GDB_THREAD_RE.match(line)
        if m_thr:
            if cur_tid is not None:
                threads.append((cur_tid, cur_frames))
            cur_tid = int(m_thr.group(2))
            cur_frames = []
            continue
        if cur_tid is None:
            # Handle single-thread bt output with no `Thread N (LWP ...)` header.
            if line.startswith("#"):
                cur_tid = -1
            else:
                continue
        m_fr = _GDB_FRAME_RE.match(line)
        if not m_fr:
            continue
        raw_sym = m_fr.group(1)
        rest = m_fr.group(2)
        m_from = _GDB_FROM_RE.search(rest)
        m_at = _GDB_AT_RE.search(rest)
        if m_from:
            image = shorten_image_name(m_from.group(1))
        elif m_at:
            image = shorten_image_name(m_at.group(1).split(":", 1)[0])
        else:
            image = "unknown"
        cur_frames.append((demangle_eln_symbol(raw_sym), image))
    if cur_tid is not None and cur_frames:
        threads.append((cur_tid, cur_frames))
    return threads


def parse_linux_native_stack(
    text: str, target_pid: Optional[int] = None
) -> dict[str, Any]:
    """Parses Linux `eu-stack`, `gstack`, or `gdb` output and `yama.ptrace_scope` errors."""
    ptrace_scope: Optional[str] = None
    m_scope = _PTRACE_SCOPE_RE.search(text)
    if m_scope:
        ptrace_scope = m_scope.group(1).rstrip(").,")
    ptrace_blocked = "Operation not permitted" in text or "EPERM" in text

    lines = text.splitlines()
    eu_threads = _parse_eustack_threads(lines)
    tool = "eu-stack"
    threads = eu_threads
    if not threads:
        threads = _parse_gdb_threads(lines)
        tool = "gdb"

    if not threads:
        return {
            "kind": "linux-stack",
            "tool": tool,
            "ptrace_scope": ptrace_scope,
            "ptrace_blocked": ptrace_blocked,
            "omitted_bg_threads": 0,
            "eln_frames": [],
            "c_frames": [],
            "leaf": None,
            "bytecode_hint": False,
        }

    main_idx = 0
    if target_pid is not None:
        for idx, (tid, _frames) in enumerate(threads):
            if tid == target_pid:
                main_idx = idx
                break
    _main_tid, frames = threads[main_idx]
    omitted_bg = max(0, len(threads) - 1)

    eln_seen: set[tuple[str, str]] = set()
    eln_frames: list[tuple[str, str]] = []
    c_seen: set[tuple[str, str]] = set()
    c_frames: list[tuple[str, str]] = []
    has_interp = False

    for sym, img in frames:
        if sym in _C_DISPATCH_INTERP:
            has_interp = True
        if img.endswith(".eln"):
            if (sym, img) not in eln_seen:
                eln_seen.add((sym, img))
                eln_frames.append((sym, img))
        elif not _is_c_boilerplate(sym) and sym not in _C_DISPATCH_INTERP:
            if (sym, img) not in c_seen:
                c_seen.add((sym, img))
                c_frames.append((sym, img))

    has_non_server_eln = any(
        not _is_server_eln_frame(sym, img) for sym, img in eln_frames
    )
    bytecode_hint = has_interp and not has_non_server_eln
    if bytecode_hint:
        for sym, img in frames:
            if sym in _C_DISPATCH_INTERP and (sym, img) not in c_seen:
                c_seen.add((sym, img))
                c_frames.insert(0, (sym, img))

    collapsed_eln = _collapse_server_eln_frames(eln_frames)

    return {
        "kind": "linux-stack",
        "tool": tool,
        "ptrace_scope": ptrace_scope,
        "ptrace_blocked": ptrace_blocked,
        "omitted_bg_threads": omitted_bg,
        "eln_frames": collapsed_eln[:6],
        "c_frames": c_frames[:5],
        "leaf": frames[0] if frames else None,
        "bytecode_hint": bytecode_hint,
    }


def parse_open_files(text: str) -> dict[str, Any]:
    """Extracts notable FDs plus Linux `/proc/<pid>/wchan` and `State` from `open-files.txt`."""
    wchan: Optional[str] = None
    proc_state: Optional[str] = None
    unix_paths: list[str] = []
    net_sockets: list[str] = []
    reg_files: list[str] = []
    pipe_count = 0
    total_fds = 0

    lines = text.splitlines()
    section = ""
    for line in lines:
        stripped = line.strip()
        if not stripped:
            continue
        if stripped.startswith("--- ") and stripped.endswith(" ---"):
            section = stripped[4:-4]
            continue
        if stripped.startswith("=== "):
            section = stripped
            continue

        if section.endswith("/wchan") and not stripped.startswith("<error:"):
            wchan = stripped
            continue
        if section.endswith("/status") and stripped.startswith("State:"):
            proc_state = stripped.split(":", 1)[1].strip()
            continue
        if section.endswith("/fd/*") and stripped.startswith("fd "):
            total_fds += 1
            if " -> " in stripped:
                target = stripped.split(" -> ", 1)[1].strip()
                if target.startswith("pipe:"):
                    pipe_count += 1
                elif target.startswith("/") and not any(
                    target.startswith(pfx) for pfx in ("/dev/", "/proc/", "/usr/", "/lib")
                ) and not target.endswith((".eln", ".so")):
                    if target not in reg_files:
                        reg_files.append(target)
            continue

        # Parse lsof output rows (both macOS and Linux).
        if stripped.startswith("COMMAND ") or stripped.startswith("lsof:"):
            continue
        parts = stripped.split()
        if len(parts) < 5 or not parts[1].isdigit():
            continue
        fd_col = parts[3]
        type_col = parts[4]
        if fd_col in ("txt", "cwd", "rtd", "mem"):
            continue
        total_fds += 1
        if type_col == "PIPE":
            pipe_count += 1
        elif type_col == "unix":
            for tok in parts[5:]:
                if tok.startswith("/") and tok not in unix_paths:
                    unix_paths.append(tok)
                    break
        elif type_col in ("IPv4", "IPv6"):
            proto_idx = next(
                (i for i, tok in enumerate(parts[5:], start=5) if tok in ("TCP", "UDP")),
                None,
            )
            desc = " ".join(parts[proto_idx:]) if proto_idx is not None else " ".join(parts[5:])
            entry = f"{type_col} {desc}".strip()
            if entry not in net_sockets:
                net_sockets.append(entry)
        elif type_col == "REG":
            idx = line.find(" /")
            if idx != -1:
                path = line[idx + 1 :].strip()
                if (
                    not any(
                        path.startswith(pfx)
                        for pfx in ("/dev/", "/System/", "/usr/", "/Library/Fonts")
                    )
                    and not path.endswith((".eln", ".dylib", ".so", ".ttf", ".otf", ".car"))
                    and path not in reg_files
                ):
                    reg_files.append(path)

    return {
        "wchan": wchan,
        "proc_state": proc_state,
        "total_fds": total_fds,
        "unix_paths": unix_paths[:3],
        "net_sockets": net_sockets[:4],
        "reg_files": reg_files[:3],
        "pipe_count": pipe_count,
    }


def parse_lisp_backtrace(text: str) -> dict[str, Any]:
    """Extracts compact metadata, top 8 frames, and last 5 `*Messages*` lines."""
    fields: dict[str, str] = {}
    frames: list[str] = []
    messages: list[str] = []
    section = "header"

    for raw in text.splitlines():
        stripped = raw.strip()
        if stripped.startswith("=== ") and stripped.endswith(" ==="):
            if "Hang Diagnostics" in stripped:
                section = "header"
            elif "Lisp Backtrace" in stripped:
                section = "backtrace"
            elif "*Messages*" in stripped:
                section = "messages"
            else:
                section = "other"
            continue
        if section == "header":
            if ": " in raw:
                k, v = raw.split(": ", 1)
                fields[k.strip()] = v.strip()
        elif section == "backtrace":
            if stripped and not stripped.startswith("<no frames>"):
                frames.append(_truncate_line(stripped, 120))
        elif section == "messages":
            if stripped and stripped != "<*Messages* buffer absent>":
                messages.append(_truncate_line(stripped, 120))

    def _timer_fn(key: str) -> str:
        val = fields.get(key, "nil")
        if val.startswith("fn="):
            return _truncate_line(val[3:].split(" repeat=", 1)[0].strip(), 40)
        return _truncate_line(val, 40)

    return {
        "current_buffer": fields.get("current-buffer", "unknown"),
        "major_mode": fields.get("major-mode", "unknown"),
        "this_command": fields.get("this-command", "nil"),
        "last_command": fields.get("last-command", "nil"),
        "gc": fields.get("gc", "n/a"),
        "timers": (
            _timer_fn("timer-event-last"),
            _timer_fn("timer-event-last-1"),
            _timer_fn("timer-event-last-2"),
        ),
        "frames": frames[:8],
        "messages": messages[-5:],
    }


def _compute_top_culprit(
    *,
    meta: Mapping[str, str],
    native: Mapping[str, Any],
    open_fds: Mapping[str, Any],
    lisp: Optional[Mapping[str, Any]],
) -> str:
    if lisp and lisp.get("frames"):
        top = lisp["frames"][0]
        # Strip leading frame index `1: ` for compact culprit label.
        cleaned = _LISP_FRAME_IDX_RE.sub("", top)
        return _truncate_line(f"lisp {cleaned}", 96)

    if native.get("kind") == "macos-sample" and native.get("total_samples", 0) > 0:
        denom = float(native["total_samples"])
        hot_eln = native.get("hot_eln", [])
        non_server = [
            (sym, img, cnt)
            for sym, img, cnt in hot_eln
            if not _is_server_eln_frame(sym, img)
        ]
        leaves = native.get("leaves", [])
        leaf_bits = [
            f"{sym} {100.0 * cnt / denom:.0f}%" for sym, _img, cnt in leaves[:2]
        ]
        leaf_suffix = f" ({', '.join(leaf_bits)})" if leaf_bits else ""
        if non_server:
            chain = " -> ".join(f"{sym} [{img}]" for sym, img, _cnt in non_server[:2])
            return _truncate_line(f"{chain}{leaf_suffix}", 96)
        if native.get("bytecode_hint"):
            pct = native.get("bytecode_pct", 0.0)
            return _truncate_line(
                f"bytecode/interpreted loop ({pct:.0f}%){leaf_suffix}", 96
            )
        hot_c = native.get("hot_c", [])
        if hot_c:
            sym, img, cnt = hot_c[0]
            return _truncate_line(
                f"{sym} [{img}] ({100.0 * cnt / denom:.0f}%){leaf_suffix}", 96
            )
        if leaves:
            return _truncate_line(f"leaf {leaf_bits[0]}", 96)

    if native.get("kind") == "linux-stack":
        eln_frames = native.get("eln_frames", [])
        non_server = [
            (sym, img)
            for sym, img in eln_frames
            if not _is_server_eln_frame(sym, img)
        ]
        if non_server:
            chain = " -> ".join(f"{sym} [{img}]" for sym, img in non_server[:2])
            return _truncate_line(chain, 96)
        if native.get("bytecode_hint"):
            leaf = native.get("leaf")
            extra = f" (leaf {leaf[0]})" if leaf else ""
            return _truncate_line(f"bytecode/interpreted loop{extra}", 96)
        c_frames = native.get("c_frames", [])
        if c_frames:
            sym, img = c_frames[0]
            return _truncate_line(f"{sym} [{img}]", 96)
        if native.get("ptrace_blocked"):
            scope = native.get("ptrace_scope") or meta.get("yama_ptrace_scope") or "1"
            wchan = open_fds.get("wchan")
            w_part = f"; wchan={wchan}" if wchan else ""
            return _truncate_line(f"ptrace blocked (yama.ptrace_scope={scope}){w_part}", 96)

    if open_fds.get("wchan"):
        return _truncate_line(f"wchan={open_fds['wchan']}", 96)
    return _truncate_line(meta.get("native_stack_status", "unavailable"), 96)


def build_bundle_summary(
    *,
    bundle_name: str,
    meta_text: str,
    native_text: Optional[str],
    open_files_text: Optional[str],
    lisp_text: Optional[str],
) -> str:
    """Builds a pre-computed `summary.txt` hard-capped at `SUMMARY_MAX_LINES` (55)."""
    meta = parse_meta_text(meta_text)
    os_field = meta.get("os", "unknown")
    is_linux = os_field.startswith("Linux") or (
        native_text is not None
        and ("=== eu-stack" in native_text or "=== gdb" in native_text or "kernel.yama.ptrace_scope" in native_text)
    )
    pid_val: Optional[int] = None
    if meta.get("pid", "").isdigit():
        pid_val = int(meta["pid"])

    if native_text:
        if is_linux and "Call graph:" not in native_text:
            native = parse_linux_native_stack(native_text, target_pid=pid_val)
        else:
            native = parse_macos_sample(native_text)
    else:
        native = {"kind": "missing"}

    open_fds = parse_open_files(open_files_text or "")
    lisp = parse_lisp_backtrace(lisp_text) if lisp_text else None
    top_culprit = _compute_top_culprit(
        meta=meta, native=native, open_fds=open_fds, lisp=lisp
    )

    def _lc(text: Optional[str]) -> int:
        return len(text.splitlines()) if text else 0

    lisp_status = meta.get("lisp_backtrace_status", "absent")
    lisp_art = (
        f"lisp-backtrace.txt ({_lc(lisp_text)}L)"
        if lisp_text
        else f"lisp-backtrace.txt (absent: {lisp_status})"
    )
    artifacts_line = (
        f"Artifacts: meta.txt ({_lc(meta_text)}L), "
        f"native-stack.txt ({_lc(native_text)}L), "
        f"open-files.txt ({_lc(open_files_text)}L), "
        f"{lisp_art}"
    )

    lines: list[str] = [
        f"Bundle: {bundle_name}",
        (
            f"Captured: {meta.get('timestamp', 'unknown')} | "
            f"OS: {os_field.split(' ', 1)[0]} | "
            f"PID: {meta.get('pid', 'unknown')} | "
            f"Trigger: {meta.get('reason', 'unknown')}"
        ),
        (
            f"Process: CPU {meta.get('cpu_pct', 'n/a')} | "
            f"RSS {format_rss_mib(meta.get('rss_kb', 'unknown'))} | "
            f"Uptime {meta.get('etime', 'unknown')} | "
            f"Socket: {meta.get('socket', 'none')}"
        ),
        f"Top culprit: {top_culprit}",
        artifacts_line,
        "",
    ]

    # Native stack section.
    proc_line = (
        f"  Linux /proc: State={open_fds.get('proc_state') or 'unknown'} | "
        f"wchan={open_fds.get('wchan') or 'unknown'}"
        if (open_fds.get("proc_state") or open_fds.get("wchan"))
        else None
    )
    if native.get("kind") == "macos-sample" and native.get("total_samples", 0) > 0:
        total = int(native["total_samples"])
        denom = float(total)
        omitted = int(native.get("omitted_bg_threads", 0))
        omitted_idle = int(native.get("omitted_idle_threads", 0))
        if omitted > 0:
            bg_label = (
                f"; {omitted} idle bg threads omitted"
                if omitted == omitted_idle
                else f"; {omitted} bg threads omitted ({omitted_idle} idle)"
            )
        else:
            bg_label = ""
        lines.append(f"Native stack (main thread, {total} samples{bg_label}):")
        hot_eln = native.get("hot_eln", [])
        if hot_eln:
            lines.append("  Hot .eln (inclusive):")
            for sym, img, cnt in hot_eln[:5]:
                lines.append(f"    {100.0 * cnt / denom:5.1f}% ({cnt:>4d}) {sym} [{img}]")
        hot_c = native.get("hot_c", [])
        if hot_c:
            lines.append("  Hot C/runtime (inclusive, non-boilerplate):")
            for sym, img, cnt in hot_c[:4]:
                lines.append(f"    {100.0 * cnt / denom:5.1f}% ({cnt:>4d}) {sym} [{img}]")
        leaves = native.get("leaves", [])
        if leaves:
            lines.append("  Main-thread leaves (self):")
            for sym, img, cnt in leaves[:4]:
                lines.append(f"    {100.0 * cnt / denom:5.1f}% ({cnt:>4d}) {sym} [{img}]")
        if native.get("bytecode_hint"):
            lines.append(_BYTECODE_HINT_NOTE)
    elif native.get("kind") == "linux-stack":
        omitted = int(native.get("omitted_bg_threads", 0))
        bg_label = f"; {omitted} bg threads omitted" if omitted else ""
        lines.append(f"Native stack (Linux {native.get('tool', 'stack')}{bg_label}):")
        if proc_line:
            lines.append(proc_line)
        if native.get("ptrace_blocked") and not native.get("eln_frames") and not native.get("c_frames"):
            scope = native.get("ptrace_scope") or meta.get("yama_ptrace_scope") or "1"
            pid_s = meta.get("pid", "<PID>")
            lines.append(
                f"  ptrace blocked (kernel.yama.ptrace_scope={scope}, EPERM): "
                f"run `sudo sysctl kernel.yama.ptrace_scope=0` or `sudo eu-stack -p {pid_s}`"
            )
        else:
            eln_frames = native.get("eln_frames", [])
            if eln_frames:
                lines.append("  Main-thread .eln frames:")
                for sym, img in eln_frames[:5]:
                    lines.append(f"    {sym} [{img}]")
            c_frames = native.get("c_frames", [])
            if c_frames:
                lines.append("  Main-thread C/runtime frames (non-boilerplate):")
                for sym, img in c_frames[:4]:
                    lines.append(f"    {sym} [{img}]")
            if native.get("bytecode_hint"):
                lines.append(_BYTECODE_HINT_NOTE)
    else:
        status_note = meta.get("native_stack_status", "unavailable")
        lines.append(f"Native stack: unavailable ({status_note})")
        if proc_line:
            lines.append(proc_line)

    lines.append("")

    # Lisp dump section.
    if lisp:
        lines.append("Lisp dump:")
        lines.append(
            "  "
            + _truncate_line(
                f"Buffer: {lisp['current_buffer']} ({lisp['major_mode']}) | "
                f"Cmd: {lisp['this_command']} (last: {lisp['last_command']}) | "
                f"GC: {lisp['gc']}",
                118,
            )
        )
        t0, t1, t2 = lisp["timers"]
        lines.append(
            "  " + _truncate_line(f"Recent timers: last={t0}, -1={t1}, -2={t2}", 118)
        )
        if lisp["frames"]:
            lines.append("  Top frames:")
            for fr in lisp["frames"][:8]:
                lines.append(f"    {fr}")
        if lisp["messages"]:
            lines.append("  Recent *Messages*:")
            for msg in lisp["messages"][-5:]:
                lines.append(f"    {msg}")
    else:
        if lisp_status == "skipped-passive":
            lines.append(
                "Lisp dump: not captured (passive mode; ask user before running --lisp or --recover)"
            )
        else:
            lines.append(f"Lisp dump: absent ({lisp_status})")

    lines.append("")

    # Notable open FDs section.
    total_fds = int(open_fds.get("total_fds", 0))
    lines.append(f"Notable open FDs ({total_fds} total; full list in open-files.txt):")
    fd_notes: list[str] = []
    for u in open_fds.get("unix_paths", [])[:2]:
        fd_notes.append(f"  unix  {u}")
    for net in open_fds.get("net_sockets", [])[:2]:
        fd_notes.append(f"  net   {net}")
    if open_fds.get("pipe_count", 0) > 0:
        fd_notes.append(f"  PIPE  {open_fds['pipe_count']} active pipes")
    for rf in open_fds.get("reg_files", [])[:2]:
        fd_notes.append(f"  file  {rf}")
    if fd_notes:
        lines.extend(fd_notes[:5])
    else:
        lines.append("  (no sockets, pipes, or notable regular files)")

    return _format_capped_lines(lines, SUMMARY_MAX_LINES, "summary")


def extract_top_culprit_from_summary(text: str) -> Optional[str]:
    """Reads `Top culprit:` from the header of `summary.txt` in O(1)."""
    for idx, line in enumerate(text.splitlines()):
        if idx > 15:
            break
        if line.startswith("Top culprit:"):
            return line.split(":", 1)[1].strip()
    return None


def format_status_report(
    *,
    live_line: str,
    socket_line: str,
    watchdog_line: str,
    watchdog_log_label: str,
    watchdog_log_lines: Sequence[str],
    crash_lines: Sequence[str],
    state_dir_label: str,
    total_bundles: int,
    bundle_rows: Sequence[tuple[str, str, str, str, str]],
) -> str:
    """Formats `--status` output, hard-capped at `STATUS_MAX_LINES` (35)."""
    lines: list[str] = [
        f"Emacs: {live_line}",
        f"Socket: {socket_line}",
        f"Watchdog: {watchdog_line}",
        f"Watchdog log ({watchdog_log_label}):",
    ]
    if watchdog_log_lines:
        for log_ln in watchdog_log_lines[-3:]:
            lines.append(f"  {_truncate_line(log_ln, 110)}")
    else:
        lines.append("  (no recent entries)")

    if crash_lines:
        for cl in crash_lines[:2]:
            lines.append(f"Crash/restart: {_truncate_line(cl, 110)}")
    else:
        lines.append("Crash/restart: none in last 7d")

    shown = min(len(bundle_rows), STATUS_MAX_BUNDLES)
    lines.append(
        f"Recent bundles ({state_dir_label}; showing {shown} of {total_bundles}):"
    )
    if bundle_rows:
        for bid, age, pid_match, trigger, culprit in bundle_rows[:STATUS_MAX_BUNDLES]:
            lines.append(
                f"  {bid} | {age} | {pid_match} | {trigger} | {_truncate_line(culprit, 64)}"
            )
    else:
        lines.append("  (none)")

    return _format_capped_lines(lines, STATUS_MAX_LINES, "status")


# ---------------------------------------------------------------------------
# Filesystem and OS I/O shell
# ---------------------------------------------------------------------------


def default_state_dir() -> str:
    xdg = os.environ.get("XDG_STATE_HOME", "").strip()
    base = xdg if xdg else os.path.expanduser("~/.local/state")
    return os.path.join(base, "emacs-hangs")


def ensure_secure_dir(path: str) -> str:
    os.makedirs(path, mode=0o700, exist_ok=True)
    os.chmod(path, 0o700)
    return path


def write_secure_file(path: str, text: str) -> None:
    """Atomically writes text to path with permissions `0600`."""
    parent = os.path.dirname(path) or "."
    tmp_path = os.path.join(parent, f".{os.path.basename(path)}.{os.getpid()}.tmp")
    fd = os.open(tmp_path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    try:
        with os.fdopen(fd, "w", encoding="utf-8", errors="replace") as fh:
            fh.write(text)
        os.chmod(tmp_path, 0o600)
        os.replace(tmp_path, path)
    except Exception:
        try:
            os.unlink(tmp_path)
        except OSError:
            pass
        raise


def dir_size_bytes(path: str) -> int:
    total = 0
    for root, _dirs, files in os.walk(path):
        for fname in files:
            try:
                total += os.lstat(os.path.join(root, fname)).st_size
            except OSError:
                pass
    return total


def _list_bundle_names_newest_first(state_dir: str) -> list[str]:
    try:
        names = os.listdir(state_dir)
    except OSError:
        return []
    dirs: list[str] = []
    for name in names:
        if name.startswith("."):
            continue
        full = os.path.join(state_dir, name)
        if os.path.isdir(full) and not os.path.islink(full):
            dirs.append(name)
    dirs.sort(reverse=True)
    return dirs


def prune_bundles(
    state_dir: str,
    *,
    keep_name: Optional[str] = None,
    max_bundles: int = DEFAULT_MAX_BUNDLES,
    max_bytes: int = DEFAULT_MAX_TOTAL_BYTES,
) -> list[str]:
    """Prunes oldest hang bundle directories exceeding count or total-byte caps."""
    entries: list[tuple[str, float, int]] = []
    for name in _list_bundle_names_newest_first(state_dir):
        full = os.path.join(state_dir, name)
        try:
            mtime = os.lstat(full).st_mtime
        except OSError:
            mtime = 0.0
        entries.append((name, mtime, dir_size_bytes(full)))
    entries.sort(key=lambda item: (item[0], item[1]))
    to_delete = select_bundles_to_prune(
        [(name, size) for name, _mtime, size in entries],
        keep_name=keep_name,
        max_bundles=max_bundles,
        max_bytes=max_bytes,
    )
    deleted: list[str] = []
    for name in to_delete:
        try:
            shutil.rmtree(os.path.join(state_dir, name))
            deleted.append(name)
        except OSError:
            pass
    return deleted


def load_cooldown_map(state_dir: str) -> dict[str, float]:
    path = os.path.join(state_dir, ".cooldown.json")
    try:
        with open(path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        if isinstance(data, dict):
            return {
                str(k): float(v)
                for k, v in data.items()
                if isinstance(v, (int, float))
            }
    except (OSError, ValueError):
        pass
    return {}


def save_cooldown_entry(
    state_dir: str,
    pid: int,
    now: float,
    cooldown_seconds: float = DEFAULT_COOLDOWN_SECONDS,
) -> None:
    data = load_cooldown_map(state_dir)
    # Drop stale entries older than 24h so the file never grows unbounded.
    cutoff = now - max(86400.0, cooldown_seconds * 4.0)
    pruned = {k: v for k, v in data.items() if v >= cutoff}
    pruned[str(pid)] = now
    write_secure_file(
        os.path.join(state_dir, ".cooldown.json"),
        json.dumps(pruned, sort_keys=True) + "\n",
    )


def pid_is_alive(pid: int) -> bool:
    if pid <= 0:
        return False
    try:
        os.kill(pid, 0)
        return True
    except ProcessLookupError:
        return False
    except PermissionError:
        return True


def run_cmd(
    argv: Sequence[str], *, timeout: float, env: Optional[Mapping[str, str]] = None
) -> subprocess.CompletedProcess:
    return subprocess.run(
        list(argv),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=timeout,
        check=False,
        env=dict(env) if env is not None else None,
    )


def find_emacsclient(system_name: str) -> Optional[str]:
    found = shutil.which("emacsclient")
    if found:
        return found
    candidates = (
        _MACOS_EMACSCLIENT_PATHS
        if system_name == "Darwin"
        else _LINUX_EMACSCLIENT_PATHS
    )
    for path in candidates:
        if os.path.isfile(path) and os.access(path, os.X_OK):
            return path
    return None


def probe_emacs_socket(
    socket_path: str,
    *,
    system_name: str,
    timeout: float = DEFAULT_PROBE_TIMEOUT,
) -> ProbeOutcome:
    """Probes an Emacs server socket without `-a` so stale sockets never spawn Emacs."""
    emacsclient = find_emacsclient(system_name)
    if not emacsclient:
        return ProbeOutcome.ERROR
    try:
        res = run_cmd(
            [emacsclient, "--socket-name", socket_path, "--eval", "(emacs-pid)"],
            timeout=timeout,
        )
    except subprocess.TimeoutExpired:
        return ProbeOutcome.TIMEOUT
    except OSError:
        return ProbeOutcome.ERROR
    if res.returncode == 0:
        return ProbeOutcome.HEALTHY
    return ProbeOutcome.NO_SOCKET


def probe_emacs_socket_with_latency(
    socket_path: str,
    *,
    system_name: str,
    timeout: float = DEFAULT_PROBE_TIMEOUT,
) -> tuple[ProbeOutcome, int]:
    """Probes an Emacs server socket and returns `(ProbeOutcome, elapsed_ms)`."""
    t0 = time.monotonic()
    outcome = probe_emacs_socket(socket_path, system_name=system_name, timeout=timeout)
    elapsed_ms = int(round((time.monotonic() - t0) * 1000.0))
    return outcome, elapsed_ms


def read_cpu_time_seconds(pid: int, system_name: str) -> Optional[float]:
    if system_name == "Linux":
        try:
            with open(f"/proc/{pid}/stat", "r", encoding="utf-8", errors="replace") as fh:
                return parse_proc_stat_cpu_seconds(fh.read(), os.sysconf("SC_CLK_TCK"))
        except OSError:
            return None
    # macOS / BSD: omit `-a` because BSD `ps -a` ignores `-p`.
    try:
        res = run_cmd(["/bin/ps", "-o", "time=", "-p", str(pid)], timeout=5.0)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if res.returncode != 0:
        return None
    return parse_ps_cpu_time(res.stdout)


def read_process_details(pid: int, system_name: str) -> dict[str, str]:
    """Collects process metadata (ppid, uid, rss, etime, cpu_time, args)."""
    details: dict[str, str] = {"pid": str(pid)}
    if system_name == "Linux":
        try:
            with open(f"/proc/{pid}/cmdline", "rb") as fh:
                raw = fh.read()
            args = " ".join(
                part.decode("utf-8", errors="replace")
                for part in raw.split(b"\x00")
                if part
            )
            details["args"] = args
        except OSError:
            pass
        try:
            with open(f"/proc/{pid}/status", "r", encoding="utf-8", errors="replace") as fh:
                for line in fh:
                    for key in ("PPid:", "Uid:", "VmRSS:", "State:"):
                        if line.startswith(key):
                            details[key[:-1].lower()] = line.split(":", 1)[1].strip()
        except OSError:
            pass
    try:
        ps_bin = "/bin/ps" if os.path.exists("/bin/ps") else "ps"
        res = run_cmd(
            [ps_bin, "-ww", "-o", "ppid=,uid=,time=,rss=,etime=,args=", "-p", str(pid)],
            timeout=5.0,
        )
        if res.returncode == 0:
            line = res.stdout.strip()
            parts = line.split(None, 5)
            if len(parts) >= 6:
                details.setdefault("ppid", parts[0])
                details.setdefault("uid", parts[1])
                details["cpu_time"] = parts[2]
                details["rss_kb"] = parts[3]
                details["etime"] = parts[4]
                details["args"] = parts[5]
    except (OSError, subprocess.TimeoutExpired):
        pass
    return details


def list_all_processes() -> list[ProcessInfo]:
    ps_bin = "/bin/ps" if os.path.exists("/bin/ps") else "ps"
    try:
        res = run_cmd(
            [ps_bin, "-axww", "-o", "pid=,ppid=,uid=,time=,args="], timeout=5.0
        )
    except (OSError, subprocess.TimeoutExpired):
        return []
    if res.returncode != 0:
        return []
    return parse_ps_table(res.stdout)


def is_socket_file(path: str) -> bool:
    try:
        return stat.S_ISSOCK(os.stat(path).st_mode)
    except OSError:
        return False


def default_socket_paths(uid: int, system_name: str) -> list[str]:
    env_dir = os.environ.get("EMACS_SERVER_DIR", "").strip()
    if system_name == "Darwin":
        if env_dir:
            return [os.path.join(env_dir, "server")]
        try:
            res = run_cmd(["/usr/bin/getconf", "DARWIN_USER_TEMP_DIR"], timeout=5.0)
            if res.returncode == 0 and res.stdout.strip():
                return [os.path.join(res.stdout.strip(), f"emacs{uid}", "server")]
        except (OSError, subprocess.TimeoutExpired):
            pass
        tmpdir = os.environ.get("TMPDIR", "").strip()
        if tmpdir:
            return [os.path.join(tmpdir, f"emacs{uid}", "server")]
        return [f"/tmp/emacs{uid}/server"]

    paths: list[str] = []
    if env_dir:
        paths.append(os.path.join(env_dir, "server"))
    xdg_runtime = os.environ.get("XDG_RUNTIME_DIR", "").strip()
    if xdg_runtime:
        paths.append(os.path.join(xdg_runtime, "emacs", "server"))
    paths.append(f"/tmp/emacs{uid}/server")
    return paths


def find_socket_owner_pid(
    socket_path: str, uid: int, system_name: str
) -> Optional[int]:
    """Finds the PID owning Unix socket socket_path via lsof/ss."""
    target_real = os.path.realpath(socket_path)
    lsof_bin = "/usr/sbin/lsof" if os.path.exists("/usr/sbin/lsof") else shutil.which("lsof")
    if lsof_bin:
        try:
            res = run_cmd(
                [lsof_bin, "-n", "-P", "-U", "-a", "-u", str(uid), "-F", "pn"],
                timeout=DEFAULT_LSOF_TIMEOUT,
            )
            if res.returncode == 0 or res.stdout:
                owners = parse_lsof_unix_socket_owners(res.stdout)
                for path, pid in owners.items():
                    if path == socket_path or os.path.realpath(path) == target_real:
                        return pid
        except (OSError, subprocess.TimeoutExpired):
            pass
    if system_name == "Linux":
        ss_bin = shutil.which("ss")
        if ss_bin:
            try:
                res = run_cmd([ss_bin, "-xlpH"], timeout=5.0)
                if res.returncode == 0:
                    return parse_ss_socket_owner(res.stdout, socket_path)
            except (OSError, subprocess.TimeoutExpired):
                pass
    return None


def discover_pid_socket(pid: int, uid: int, system_name: str) -> Optional[str]:
    """Discovers an Emacs server socket owned by a specific PID, if any."""
    lsof_bin = "/usr/sbin/lsof" if os.path.exists("/usr/sbin/lsof") else shutil.which("lsof")
    if lsof_bin:
        try:
            res = run_cmd(
                [lsof_bin, "-n", "-P", "-p", str(pid), "-a", "-U", "-F", "n"],
                timeout=DEFAULT_LSOF_TIMEOUT,
            )
            if res.returncode == 0 or res.stdout:
                for sock in parse_lsof_pid_sockets(res.stdout):
                    if f"emacs{uid}" in sock or "/emacs/" in sock:
                        return sock
        except (OSError, subprocess.TimeoutExpired):
            pass
    if system_name == "Linux":
        for candidate in default_socket_paths(uid, system_name):
            if is_socket_file(candidate):
                owner = find_socket_owner_pid(candidate, uid, system_name)
                if owner == pid:
                    return candidate
    return None


def _systemctl_user_show(
    unit: str, props: Sequence[str], *, timeout: float = 3.0
) -> Optional[dict[str, str]]:
    systemctl = shutil.which("systemctl")
    if not systemctl:
        return None
    argv = [systemctl, "--user", "show"]
    for prop in props:
        argv.extend(["-p", prop])
    argv.append(unit)
    try:
        res = run_cmd(argv, timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if res.returncode != 0:
        return None
    return dict(ln.split("=", 1) for ln in res.stdout.splitlines() if "=" in ln)


def find_linux_systemd_emacs_pid() -> Optional[int]:
    kv = _systemctl_user_show(
        "emacs.service", ("ActiveState", "MainPID"), timeout=5.0
    )
    if not kv or kv.get("ActiveState") != "active":
        return None
    main_pid = kv.get("MainPID", "")
    if main_pid.isdigit() and int(main_pid) > 0:
        return int(main_pid)
    return None


def discover_target(
    *,
    explicit_pid: Optional[int],
    explicit_socket: Optional[str],
    uid: int,
    system_name: str,
) -> Optional[TargetEmacs]:
    """Resolves the target Emacs PID and server socket path."""
    if explicit_pid is not None:
        if not pid_is_alive(explicit_pid):
            return None
        details = read_process_details(explicit_pid, system_name)
        sock = explicit_socket or discover_pid_socket(explicit_pid, uid, system_name)
        return TargetEmacs(
            pid=explicit_pid,
            socket_path=sock,
            args=details.get("args", ""),
        )

    if explicit_socket is not None:
        if not is_socket_file(explicit_socket):
            return None
        owner = find_socket_owner_pid(explicit_socket, uid, system_name)
        if owner is None or not pid_is_alive(owner):
            return None
        details = read_process_details(owner, system_name)
        return TargetEmacs(
            pid=owner,
            socket_path=explicit_socket,
            args=details.get("args", ""),
        )

    procs = list_all_processes()
    proc_by_pid = {p.pid: p for p in procs}

    # 1. Linux systemd --user emacs.service primary check.
    if system_name == "Linux":
        sd_pid = find_linux_systemd_emacs_pid()
        if sd_pid is not None and pid_is_alive(sd_pid):
            proc = proc_by_pid.get(sd_pid)
            args = proc.args if proc else read_process_details(sd_pid, system_name).get("args", "")
            if is_candidate_emacs_process(args):
                sock = discover_pid_socket(sd_pid, uid, system_name)
                if sock is None:
                    for cand in default_socket_paths(uid, system_name):
                        if is_socket_file(cand):
                            sock = cand
                            break
                return TargetEmacs(pid=sd_pid, socket_path=sock, args=args)

    # 2. Default server socket discovery.
    for sock in default_socket_paths(uid, system_name):
        if not is_socket_file(sock):
            continue
        owner = find_socket_owner_pid(sock, uid, system_name)
        if owner is None:
            continue
        proc = proc_by_pid.get(owner)
        if proc is None:
            continue
        if proc.uid == uid and is_candidate_emacs_process(proc.args):
            return TargetEmacs(pid=owner, socket_path=sock, args=proc.args)

    # 3. Fallback: non-server GUI Emacs owned by current user.
    fallback = select_fallback_gui_emacs(procs, uid)
    if fallback is not None:
        sock = discover_pid_socket(fallback.pid, uid, system_name)
        return TargetEmacs(pid=fallback.pid, socket_path=sock, args=fallback.args)
    return None


def is_screen_locked(uid: int, system_name: str) -> bool:
    if system_name != "Darwin":
        return False
    try:
        res = subprocess.run(
            ["/usr/sbin/ioreg", "-n", "Root", "-d1", "-a"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=5.0,
            check=False,
        )
        if res.returncode == 0:
            return parse_macos_screen_locked(res.stdout, uid)
    except (OSError, subprocess.TimeoutExpired):
        pass
    return False


def send_local_notification(title: str, body: str, system_name: str) -> bool:
    """Sends a fail-soft local desktop notification (never remote ntfy)."""
    clean_body = " | ".join(ln.strip() for ln in body.splitlines() if ln.strip())
    if not clean_body:
        return False
    if system_name == "Darwin":
        script = (
            "on run argv\n"
            "  display notification (item 1 of argv) with title (item 2 of argv)\n"
            "end run\n"
        )
        try:
            res = run_cmd(
                ["/usr/bin/osascript", "-e", script, clean_body, title],
                timeout=5.0,
            )
            return res.returncode == 0
        except (OSError, subprocess.TimeoutExpired):
            return False
    notify_send = shutil.which("notify-send")
    if notify_send:
        try:
            res = run_cmd(
                [notify_send, "-u", "normal", title, clean_body], timeout=5.0
            )
            return res.returncode == 0
        except (OSError, subprocess.TimeoutExpired):
            return False
    return False


def collect_open_files(pid: int, bundle_dir: str, system_name: str) -> str:
    """Writes open-files.txt (0600) and returns short status string."""
    out_path = os.path.join(bundle_dir, "open-files.txt")
    sections: list[str] = []
    status = "ok"

    if system_name == "Linux":
        sections.append(collect_linux_proc_snapshot(pid))

    lsof_bin = "/usr/sbin/lsof" if os.path.exists("/usr/sbin/lsof") else shutil.which("lsof")
    if lsof_bin:
        try:
            res = run_cmd(
                [lsof_bin, "-n", "-P", "-a", "-d", "^txt", "-p", str(pid)],
                timeout=DEFAULT_LSOF_TIMEOUT,
            )
            sections.append(f"=== lsof -n -P -a -d ^txt -p {pid} (rc={res.returncode}) ===")
            sections.append(res.stdout)
            if res.stderr.strip():
                sections.append(f"--- stderr ---\n{res.stderr.strip()}")
            if res.returncode != 0 and system_name != "Linux":
                status = f"lsof-rc-{res.returncode}"
        except subprocess.TimeoutExpired:
            sections.append(f"=== lsof timed out after {DEFAULT_LSOF_TIMEOUT}s ===")
            status = "lsof-timeout"
        except OSError as exc:
            sections.append(f"=== lsof error: {exc} ===")
            status = "lsof-error"
    elif system_name != "Linux":
        sections.append("=== lsof not found ===")
        status = "lsof-missing"

    write_secure_file(out_path, "\n".join(sections).rstrip() + "\n")
    return status


def collect_linux_proc_snapshot(pid: int) -> str:
    """Collects ptrace-free `/proc/<pid>` diagnostics on Linux."""
    lines: list[str] = [f"=== /proc/{pid} snapshot ==="]
    for name in ("cmdline", "wchan", "stat", "status"):
        p = f"/proc/{pid}/{name}"
        try:
            with open(p, "rb") as fh:
                raw = fh.read()
            if name == "cmdline":
                txt = " ".join(
                    s.decode("utf-8", errors="replace") for s in raw.split(b"\x00") if s
                )
            else:
                txt = raw.decode("utf-8", errors="replace").strip()
            lines.append(f"--- {p} ---\n{txt}")
        except OSError as exc:
            lines.append(f"--- {p} ---\n<error: {exc}>")

    lines.append(f"--- /proc/{pid}/task/*/wchan ---")
    task_dir = f"/proc/{pid}/task"
    try:
        for tid in sorted(os.listdir(task_dir)):
            comm = _read_text_quiet(f"{task_dir}/{tid}/comm").strip()
            wchan = _read_text_quiet(f"{task_dir}/{tid}/wchan").strip()
            lines.append(f"tid={tid} comm={comm} wchan={wchan}")
    except OSError as exc:
        lines.append(f"<error: {exc}>")

    lines.append(f"--- /proc/{pid}/fd/* ---")
    fd_dir = f"/proc/{pid}/fd"
    try:
        for fd_name in sorted(os.listdir(fd_dir), key=lambda x: int(x) if x.isdigit() else 999999):
            try:
                target = os.readlink(os.path.join(fd_dir, fd_name))
            except OSError as exc:
                target = f"<error: {exc}>"
            lines.append(f"fd {fd_name} -> {target}")
    except OSError as exc:
        lines.append(f"<error: {exc}>")

    return "\n".join(lines)


def _read_text_quiet(path: str) -> str:
    try:
        with open(path, "r", encoding="utf-8", errors="replace") as fh:
            return fh.read()
    except OSError as exc:
        return f"<error: {exc}>"


def read_linux_ptrace_scope() -> Optional[str]:
    try:
        with open("/proc/sys/kernel/yama/ptrace_scope", "r", encoding="utf-8") as fh:
            return fh.read().strip()
    except OSError:
        return None


def collect_native_stack(
    pid: int, bundle_dir: str, system_name: str, sample_seconds: int
) -> str:
    """Writes native-stack.txt (0600) and returns short status string."""
    out_path = os.path.join(bundle_dir, "native-stack.txt")
    if system_name == "Darwin":
        tmp_path = os.path.join(bundle_dir, f".native-stack.{os.getpid()}.tmp")
        # Pre-create with 0600 before /usr/bin/sample writes into it.
        fd = os.open(tmp_path, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
        os.close(fd)
        timeout = float(sample_seconds) + 15.0
        try:
            res = run_cmd(
                ["/usr/bin/sample", str(pid), str(sample_seconds), "-file", tmp_path],
                timeout=timeout,
            )
            if os.path.exists(tmp_path):
                os.chmod(tmp_path, 0o600)
            if res.returncode == 0 and os.path.exists(tmp_path) and os.path.getsize(tmp_path) > 0:
                os.replace(tmp_path, out_path)
                os.chmod(out_path, 0o600)
                return "ok:sample"
            body = (
                f"/usr/bin/sample failed (rc={res.returncode})\n"
                f"stdout:\n{res.stdout}\n"
                f"stderr:\n{res.stderr}\n"
            )
            write_secure_file(out_path, body)
            return f"sample-rc-{res.returncode}"
        except subprocess.TimeoutExpired:
            write_secure_file(
                out_path, f"/usr/bin/sample timed out after {timeout:.0f}s\n"
            )
            return "sample-timeout"
        except OSError as exc:
            write_secure_file(out_path, f"/usr/bin/sample error: {exc}\n")
            return "sample-error"
        finally:
            if os.path.exists(tmp_path):
                try:
                    os.unlink(tmp_path)
                except OSError:
                    pass

    # Linux native stack fail-soft chain: eu-stack -> gstack -> gdb, plus /proc/stack.
    sections: list[str] = []
    ptrace_scope = read_linux_ptrace_scope()
    if ptrace_scope is not None:
        sections.append(f"kernel.yama.ptrace_scope = {ptrace_scope}")

    tool_commands: list[tuple[str, list[str]]] = []
    eu_stack = shutil.which("eu-stack")
    if eu_stack:
        tool_commands.append(("eu-stack", [eu_stack, "-p", str(pid)]))
    gstack = shutil.which("gstack")
    if gstack:
        tool_commands.append(("gstack", [gstack, str(pid)]))
    gdb = shutil.which("gdb")
    if gdb:
        tool_commands.append(
            (
                "gdb",
                [
                    gdb,
                    "-batch",
                    "-nx",
                    "-ex",
                    "set pagination off",
                    "-ex",
                    "thread apply all bt",
                    "-p",
                    str(pid),
                ],
            )
        )

    status = "no-stack-tool"
    saw_eperm = False
    for name, argv in tool_commands:
        try:
            res = run_cmd(argv, timeout=DEFAULT_LINUX_STACK_TIMEOUT)
            sections.append(f"=== {name} (rc={res.returncode}) ===")
            if res.stdout.strip():
                sections.append(res.stdout.rstrip())
            if res.stderr.strip():
                sections.append(f"--- stderr ---\n{res.stderr.strip()}")
            combined = f"{res.stdout}\n{res.stderr}"
            if "Operation not permitted" in combined or "EPERM" in combined:
                saw_eperm = True
            if res.returncode == 0 and res.stdout.strip():
                status = f"ok:{name}"
                break
            status = f"{name}-rc-{res.returncode}"
        except subprocess.TimeoutExpired:
            sections.append(
                f"=== {name} timed out after {DEFAULT_LINUX_STACK_TIMEOUT:.0f}s ==="
            )
            status = f"{name}-timeout"
        except OSError as exc:
            sections.append(f"=== {name} error: {exc} ===")
            status = f"{name}-error"

    if saw_eperm:
        sections.append(
            "\nNote: ptrace attachment was denied (kernel.yama.ptrace_scope="
            f"{ptrace_scope or 'unknown'}). To allow same-UID native stack "
            "capture, run `sudo sysctl kernel.yama.ptrace_scope=0` or run "
            f"`sudo eu-stack -p {pid}` manually."
        )

    sections.append(f"=== /proc/{pid}/stack (best-effort) ===")
    sections.append(_read_text_quiet(f"/proc/{pid}/stack").strip())
    write_secure_file(out_path, "\n".join(sections).rstrip() + "\n")
    return status


def request_lisp_dump(
    pid: int,
    state_dir: str,
    bundle_dir: str,
    *,
    lisp_mode: str,
    clock: Clock,
    wait_seconds: float = DEFAULT_LISP_WAIT_SECONDS,
) -> str:
    """Arms `.req-<pid>.json`, sends SIGUSR2, waits for `lisp-backtrace.txt`, cleans up."""
    req_path = os.path.join(state_dir, f".req-{pid}.json")
    out_path = os.path.join(bundle_dir, "lisp-backtrace.txt")
    payload = {"mode": lisp_mode, "out": out_path, "ts": clock.wall()}
    write_secure_file(req_path, json.dumps(payload) + "\n")
    try:
        try:
            os.kill(pid, signal.SIGUSR2)
        except OSError as exc:
            return f"sigusr2-error:{exc}"
        deadline = clock.monotonic() + wait_seconds
        while clock.monotonic() < deadline:
            if os.path.isfile(out_path):
                return "ok"
            clock.sleep(0.1)
        return "ok" if os.path.isfile(out_path) else "timeout"
    finally:
        try:
            os.unlink(req_path)
        except OSError:
            pass


def capture_bundle(
    target: TargetEmacs,
    *,
    state_dir: str,
    mode: str,
    reason: str,
    sample_seconds: int,
    system_name: str,
    clock: Clock,
    hang_class: Optional[str] = None,
    cpu_pct: Optional[float] = None,
) -> str:
    """Creates a secured hang bundle directory and collects all enabled artifacts."""
    ensure_secure_dir(state_dir)
    stamp = datetime.datetime.fromtimestamp(clock.wall()).strftime("%Y%m%d-%H%M%S")
    safe_reason = re.sub(r"[^A-Za-z0-9_-]+", "-", reason).strip("-")[:48] or "capture"
    bundle_name = f"{stamp}-{target.pid}-{safe_reason}"
    bundle_dir = os.path.join(state_dir, bundle_name)
    # Disambiguate if two manual captures happen in the same second.
    suffix = 1
    while os.path.exists(bundle_dir):
        suffix += 1
        bundle_name = f"{stamp}-{target.pid}-{safe_reason}-{suffix}"
        bundle_dir = os.path.join(state_dir, bundle_name)
    ensure_secure_dir(bundle_dir)

    details = read_process_details(target.pid, system_name)
    open_files_status = collect_open_files(target.pid, bundle_dir, system_name)
    # Always collect native stack BEFORE any SIGUSR2 so the signal handler never
    # pollutes the C/native-comp stack.
    native_status = collect_native_stack(
        target.pid, bundle_dir, system_name, sample_seconds
    )

    if mode == "lisp":
        lisp_status = request_lisp_dump(
            target.pid, state_dir, bundle_dir, lisp_mode="dump", clock=clock
        )
    elif mode == "recover":
        lisp_status = request_lisp_dump(
            target.pid, state_dir, bundle_dir, lisp_mode="unwind", clock=clock
        )
    else:
        lisp_status = "skipped-passive"

    meta_lines = [
        f"timestamp: {datetime.datetime.fromtimestamp(clock.wall()).astimezone().isoformat()}",
        f"os: {system_name} ({platform.release()} / {platform.machine()})",
        f"mode: {mode}",
        f"reason: {reason}",
        f"hang_class: {hang_class or 'manual'}",
        f"cpu_pct: {f'{cpu_pct:.1f}%' if cpu_pct is not None else 'n/a'}",
        f"pid: {target.pid}",
        f"ppid: {details.get('ppid', 'unknown')}",
        f"uid: {details.get('uid', str(os.getuid()))}",
        f"rss_kb: {details.get('rss_kb', details.get('vmrss', 'unknown'))}",
        f"etime: {details.get('etime', 'unknown')}",
        f"cpu_time: {details.get('cpu_time', 'unknown')}",
        f"socket: {target.socket_path or 'none'}",
        f"args: {details.get('args', target.args)}",
        f"open_files_status: {open_files_status}",
        f"native_stack_status: {native_status}",
        f"lisp_backtrace_status: {lisp_status}",
    ]
    if system_name == "Linux":
        meta_lines.append(
            f"yama_ptrace_scope: {read_linux_ptrace_scope() or 'unavailable'}"
        )
    write_secure_file(
        os.path.join(bundle_dir, "meta.txt"), "\n".join(meta_lines) + "\n"
    )
    summary_text = build_bundle_summary_from_dir(bundle_dir)
    write_secure_file(os.path.join(bundle_dir, "summary.txt"), summary_text)
    prune_bundles(state_dir, keep_name=bundle_name)
    return bundle_dir


def _read_optional_file(path: str) -> Optional[str]:
    if not os.path.isfile(path):
        return None
    try:
        with open(path, "r", encoding="utf-8", errors="replace") as fh:
            return fh.read()
    except OSError:
        return None


def build_bundle_summary_from_dir(bundle_dir: str) -> str:
    """Builds `summary.txt` content from raw files inside bundle_dir (read-only)."""
    bundle_name = os.path.basename(os.path.normpath(bundle_dir))
    return build_bundle_summary(
        bundle_name=bundle_name,
        meta_text=_read_optional_file(os.path.join(bundle_dir, "meta.txt")) or "",
        native_text=_read_optional_file(os.path.join(bundle_dir, "native-stack.txt")),
        open_files_text=_read_optional_file(os.path.join(bundle_dir, "open-files.txt")),
        lisp_text=_read_optional_file(os.path.join(bundle_dir, "lisp-backtrace.txt")),
    )


def resolve_bundle_dir(
    state_dir: str, selector: str
) -> tuple[Optional[str], Optional[str]]:
    """Resolves `latest`, exact bundle name, or unambiguous suffix to a bundle path."""
    bundles = _list_bundle_names_newest_first(state_dir)
    if not bundles:
        return None, f"No hang bundles found in {state_dir}."
    if selector == "latest":
        return os.path.join(state_dir, bundles[0]), None
    if selector in bundles:
        return os.path.join(state_dir, selector), None
    matches = [name for name in bundles if name.endswith(selector)]
    if len(matches) == 1:
        return os.path.join(state_dir, matches[0]), None
    if len(matches) > 1:
        preview = ", ".join(matches[:5])
        return (
            None,
            f"Ambiguous bundle suffix '{selector}' matched {len(matches)} bundles: {preview}",
        )
    return None, f"Bundle '{selector}' not found in {state_dir}."


def _read_tail_nonempty_lines(path: str, limit: int = 3, max_bytes: int = 16384) -> list[str]:
    try:
        with open(path, "rb") as fh:
            fh.seek(0, os.SEEK_END)
            size = fh.tell()
            fh.seek(max(0, size - max_bytes))
            raw = fh.read().decode("utf-8", errors="replace")
    except OSError:
        return []
    lines = [ln.strip() for ln in raw.splitlines() if ln.strip()]
    return lines[-limit:]


def _is_watchdog_lock_held(state_dir: str) -> bool:
    """Checks `.watchdog.lock` strictly read-only without creating files."""
    lock_path = os.path.join(state_dir, ".watchdog.lock")
    if not os.path.isfile(lock_path):
        return False
    try:
        fd = os.open(lock_path, os.O_RDONLY)
    except OSError:
        return False
    try:
        try:
            fcntl.flock(fd, fcntl.LOCK_SH | fcntl.LOCK_NB)
        except BlockingIOError:
            return True
        try:
            fcntl.flock(fd, fcntl.LOCK_UN)
        except OSError:
            pass
        return False
    finally:
        os.close(fd)


def collect_watchdog_status(
    state_dir: str,
    *,
    target_pid: Optional[int],
    now: float,
    uid: int,
    system_name: str,
) -> tuple[str, str, list[str]]:
    """Collects read-only watchdog active/lock/cooldown state and last 3 log lines."""
    lock_label = "held" if _is_watchdog_lock_held(state_dir) else "free"
    cooldown_map = load_cooldown_map(state_dir)
    if target_pid is not None and cooldown_active(cooldown_map, target_pid, now):
        rem = max(0.0, DEFAULT_COOLDOWN_SECONDS - (now - float(cooldown_map[str(target_pid)])))
        cd_label = f"active ({int(rem // 60)}m{int(rem % 60):02d}s left)"
    else:
        cd_label = "clear"

    if system_name == "Darwin":
        service_state = "not loaded"
        try:
            res = run_cmd(
                ["/bin/launchctl", "print", f"gui/{uid}/com.cashweaver.emacs-hang-watchdog"],
                timeout=3.0,
            )
            if res.returncode == 0:
                m_state = re.search(r"^\s*state\s*=\s*(.+)$", res.stdout, re.MULTILINE)
                service_state = (
                    f"loaded ({m_state.group(1).strip()})" if m_state else "loaded"
                )
        except (OSError, subprocess.TimeoutExpired):
            service_state = "unknown"
        log_path = os.path.expanduser("~/Library/Logs/emacs-hang-watchdog.log")
        log_lines = _read_tail_nonempty_lines(log_path, limit=3)
        return (
            f"{service_state} | lock={lock_label} | cooldown={cd_label}",
            "~/Library/Logs/emacs-hang-watchdog.log",
            log_lines,
        )

    service_state = "unknown"
    kv = _systemctl_user_show(
        "emacs-hang-watchdog.timer",
        ("ActiveState", "SubState", "LastTriggerUSec"),
    )
    if kv:
        active = kv.get("ActiveState", "unknown")
        sub = kv.get("SubState", "")
        last_trig = kv.get("LastTriggerUSec", "")
        service_state = f"{active} ({sub})" if sub else active
        if last_trig and last_trig != "n/a":
            service_state = f"{service_state}, last={last_trig}"

    log_lines = []
    journalctl = shutil.which("journalctl")
    if journalctl:
        try:
            res = run_cmd(
                [
                    journalctl,
                    "--user",
                    "-u",
                    "emacs-hang-watchdog.service",
                    "-n",
                    "3",
                    "--no-pager",
                    "-o",
                    "short-iso",
                ],
                timeout=3.0,
            )
            if res.returncode == 0:
                log_lines = [
                    ln.strip()
                    for ln in res.stdout.splitlines()
                    if ln.strip() and not ln.startswith("-- ")
                ][-3:]
        except (OSError, subprocess.TimeoutExpired):
            pass
    return (
        f"{service_state} | lock={lock_label} | cooldown={cd_label}",
        "journalctl --user -u emacs-hang-watchdog.service",
        log_lines,
    )


def collect_crash_indicator(
    now: float,
    system_name: str,
    *,
    macos_diag_dir: Optional[str] = None,
) -> list[str]:
    """Collects recent macOS `.ips` crash reports or Linux service/coredump indicators."""
    if system_name == "Darwin":
        diag_dir = macos_diag_dir or os.path.expanduser(
            "~/Library/Logs/DiagnosticReports"
        )
        try:
            names = os.listdir(diag_dir)
        except OSError:
            return []
        recent: list[tuple[float, str]] = []
        cutoff = now - CRASH_LOOKBACK_SECONDS
        for name in names:
            if not (name.startswith("Emacs") and name.endswith(".ips")):
                continue
            full = os.path.join(diag_dir, name)
            try:
                mtime = os.stat(full).st_mtime
            except OSError:
                continue
            if mtime >= cutoff:
                recent.append((mtime, name))
        if not recent:
            return []
        recent.sort(reverse=True)
        newest_mtime, newest_name = recent[0]
        extra = f" (+{len(recent) - 1} more in 7d)" if len(recent) > 1 else ""
        return [
            f"~/Library/Logs/DiagnosticReports/{newest_name} ({format_age(now - newest_mtime)}){extra}"
        ]

    lines: list[str] = []
    kv = _systemctl_user_show(
        "emacs.service", ("Result", "ExecMainStatus", "ActiveEnterTimestamp")
    )
    if kv:
        result = kv.get("Result", "")
        exit_status = kv.get("ExecMainStatus", "")
        entered = kv.get("ActiveEnterTimestamp", "")
        if result or entered:
            lines.append(
                f"emacs.service Result={result or 'n/a'} "
                f"ExecMainStatus={exit_status or 'n/a'} "
                f"ActiveEnter={entered or 'n/a'}"
            )

    coredumpctl = shutil.which("coredumpctl")
    if coredumpctl:
        try:
            res = run_cmd(
                [coredumpctl, "list", "--no-pager", "-n", "3", "emacs"], timeout=3.0
            )
            if res.returncode == 0:
                rows = [
                    ln.strip()
                    for ln in res.stdout.splitlines()
                    if ln.strip() and not ln.lstrip().startswith("TIME ")
                ]
                if rows:
                    lines.append(f"coredumpctl: {rows[-1]}")
        except (OSError, subprocess.TimeoutExpired):
            pass
    return lines


def _read_head_text(path: str, max_lines: int = 20) -> Optional[str]:
    try:
        out: list[str] = []
        with open(path, "r", encoding="utf-8", errors="replace") as fh:
            for _ in range(max_lines):
                line = fh.readline()
                if not line:
                    break
                out.append(line)
        return "".join(out)
    except OSError:
        return None


def _bundle_timestamp_epoch(
    bundle_name: str, bundle_dir: str, meta_timestamp: Optional[str] = None
) -> float:
    if meta_timestamp:
        try:
            return datetime.datetime.fromisoformat(meta_timestamp).timestamp()
        except ValueError:
            pass
    m = _BUNDLE_NAME_RE.match(bundle_name)
    if m:
        try:
            dt = datetime.datetime.strptime(m.group(1), "%Y%m%d-%H%M%S")
            return dt.timestamp()
        except ValueError:
            pass
    try:
        return os.stat(bundle_dir).st_mtime
    except OSError:
        return 0.0


def collect_recent_bundle_rows(
    state_dir: str,
    *,
    live_pid: Optional[int],
    now: float,
    limit: int = STATUS_MAX_BUNDLES,
) -> tuple[int, list[tuple[str, str, str, str, str]]]:
    """Reads up to `limit` newest bundles in O(1) per bundle via `summary.txt`/`meta.txt`."""
    bundles = _list_bundle_names_newest_first(state_dir)
    rows: list[tuple[str, str, str, str, str]] = []
    for name in bundles[:limit]:
        bdir = os.path.join(state_dir, name)
        m = _BUNDLE_NAME_RE.match(name)
        meta_head = _read_head_text(os.path.join(bdir, "meta.txt"), max_lines=25)
        meta = parse_meta_text(meta_head or "")

        b_pid: Optional[int] = None
        if meta.get("pid", "").isdigit():
            b_pid = int(meta["pid"])
        elif m:
            b_pid = int(m.group(2))

        trigger = meta.get("reason") or (m.group(3) if m else "unknown")
        ts_epoch = _bundle_timestamp_epoch(name, bdir, meta.get("timestamp"))
        age = format_age(now - ts_epoch) if ts_epoch > 0 else "unknown"
        pid_match = "current" if (live_pid is not None and b_pid == live_pid) else "older"

        summary_head = _read_head_text(os.path.join(bdir, "summary.txt"), max_lines=16)
        culprit = (
            extract_top_culprit_from_summary(summary_head)
            if summary_head is not None
            else None
        )
        if not culprit:
            culprit = meta.get("native_stack_status") or "(no summary.txt)"
        rows.append((name, age, pid_match, trigger, culprit))
    return len(bundles), rows


def _find_stale_socket(
    explicit_socket: Optional[str], uid: int, system_name: str
) -> Optional[str]:
    candidates = (
        [explicit_socket]
        if explicit_socket
        else default_socket_paths(uid, system_name)
    )
    for cand in candidates:
        if is_socket_file(cand):
            return cand
    return None


def run_status(
    args: argparse.Namespace, *, system_name: str, clock: Clock
) -> int:
    """Strictly read-only diagnostic overview for humans and agents."""
    uid = os.getuid()
    now = clock.wall()
    target = discover_target(
        explicit_pid=args.pid,
        explicit_socket=args.socket,
        uid=uid,
        system_name=system_name,
    )

    if target is not None:
        details = read_process_details(target.pid, system_name)
        rss = format_rss_mib(details.get("rss_kb", details.get("vmrss", "unknown")))
        uptime = details.get("etime", "unknown")
        if target.socket_path:
            outcome, ms = probe_emacs_socket_with_latency(
                target.socket_path, system_name=system_name
            )
            if outcome is ProbeOutcome.HEALTHY:
                health = f"RESPONSIVE ({ms}ms)"
            elif outcome is ProbeOutcome.TIMEOUT:
                health = f"UNRESPONSIVE (timed out >{int(DEFAULT_PROBE_TIMEOUT)}s - LIVE HANG)"
            elif outcome is ProbeOutcome.NO_SOCKET:
                health = "NO SERVER SOCKET (stale or closed)"
            else:
                health = f"PROBE ERROR ({outcome.value})"
            socket_line = target.socket_path
        else:
            health = "RUNNING (no server socket)"
            socket_line = "none"
        live_line = f"PID {target.pid} | {health} | RSS {rss} | Uptime {uptime}"
        live_pid: Optional[int] = target.pid
    else:
        stale = _find_stale_socket(args.socket, uid, system_name)
        if stale:
            live_line = "NOT RUNNING (stale socket present)"
            socket_line = f"{stale} (stale - no live owner)"
        else:
            live_line = "NOT RUNNING"
            socket_line = "none"
        live_pid = None

    wd_line, wd_log_label, wd_log_lines = collect_watchdog_status(
        args.state_dir,
        target_pid=live_pid,
        now=now,
        uid=uid,
        system_name=system_name,
    )
    crash_lines = collect_crash_indicator(now, system_name)
    total_bundles, bundle_rows = collect_recent_bundle_rows(
        args.state_dir, live_pid=live_pid, now=now
    )
    home = os.path.expanduser("~")
    state_label = (
        "~" + args.state_dir[len(home) :]
        if args.state_dir.startswith(home + os.sep)
        else args.state_dir
    )
    report = format_status_report(
        live_line=live_line,
        socket_line=socket_line,
        watchdog_line=wd_line,
        watchdog_log_label=wd_log_label,
        watchdog_log_lines=wd_log_lines,
        crash_lines=crash_lines,
        state_dir_label=state_label,
        total_bundles=total_bundles,
        bundle_rows=bundle_rows,
    )
    sys.stdout.write(report)
    return 0


def run_inspect(args: argparse.Namespace) -> int:
    """Strictly read-only bundle summary printer (synthesizes without writing if absent)."""
    bundle_dir, err = resolve_bundle_dir(args.state_dir, args.inspect)
    if err or bundle_dir is None:
        print(err or "Bundle not found.", file=sys.stderr)
        return 1
    summary_path = os.path.join(bundle_dir, "summary.txt")
    summary_text = _read_optional_file(summary_path)
    if summary_text is None:
        summary_text = build_bundle_summary_from_dir(bundle_dir)
    sys.stdout.write(
        _format_capped_lines(summary_text.splitlines(), SUMMARY_MAX_LINES, "summary")
    )
    return 0


def run_watchdog(
    args: argparse.Namespace, *, system_name: str, clock: Clock
) -> int:
    state_dir = ensure_secure_dir(args.state_dir)
    lock_path = os.path.join(state_dir, ".watchdog.lock")
    lock_fd = os.open(lock_path, os.O_WRONLY | os.O_CREAT, 0o600)
    try:
        try:
            fcntl.flock(lock_fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            return 0

        uid = os.getuid()
        if is_screen_locked(uid, system_name):
            return 0

        target = discover_target(
            explicit_pid=args.pid,
            explicit_socket=args.socket,
            uid=uid,
            system_name=system_name,
        )
        if target is None:
            return 0

        cooldown_map = load_cooldown_map(state_dir)
        if cooldown_active(cooldown_map, target.pid, clock.wall()):
            return 0

        decision = evaluate_watchdog(
            target,
            clock=clock,
            probe_socket=lambda sock: probe_emacs_socket(
                sock, system_name=system_name
            ),
            read_cpu_time=lambda pid: read_cpu_time_seconds(pid, system_name),
            pid_alive=pid_is_alive,
        )
        if decision.action is not WatchdogAction.CAPTURE:
            return 0

        # Watchdog capture is strictly passive: zero SIGUSR2, zero `(top-level)`.
        bundle_dir = capture_bundle(
            target,
            state_dir=state_dir,
            mode="passive",
            reason=decision.reason,
            sample_seconds=args.sample_seconds,
            system_name=system_name,
            clock=clock,
            hang_class=decision.hang_class,
            cpu_pct=decision.cpu_pct,
        )
        save_cooldown_entry(state_dir, target.pid, clock.wall())

        ts_iso = datetime.datetime.fromtimestamp(clock.wall()).astimezone().isoformat()
        cpu_str = f"{decision.cpu_pct:.1f}%" if decision.cpu_pct is not None else "n/a"
        print(
            f"{ts_iso} captured pid={target.pid} class={decision.hang_class} "
            f"cpu={cpu_str} bundle={bundle_dir}"
        )

        if not args.no_notify and not is_screen_locked(uid, system_name):
            cpu_label = (
                f", {decision.cpu_pct:.0f}% CPU"
                if decision.cpu_pct is not None
                else ""
            )
            send_local_notification(
                "Emacs unresponsive",
                (
                    f"PID {target.pid} ({decision.hang_class}{cpu_label}) "
                    f"saved to {bundle_dir}. Run emacs-hang-dump --lisp or emacs-unstuck."
                ),
                system_name,
            )
        return 0
    finally:
        try:
            fcntl.flock(lock_fd, fcntl.LOCK_UN)
        except OSError:
            pass
        os.close(lock_fd)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Inspect or capture Emacs hang diagnostics passively or via armed SIGUSR2."
    )
    mode_group = parser.add_mutually_exclusive_group()
    mode_group.add_argument(
        "--status",
        action="store_true",
        help="[read-only] Show live Emacs health, watchdog status, recent crashes, and newest 10 bundles.",
    )
    mode_group.add_argument(
        "--inspect",
        nargs="?",
        const="latest",
        default=None,
        metavar="BUNDLE",
        help="[read-only] Print summary.txt for latest (default) or a named bundle without writing.",
    )
    mode_group.add_argument(
        "--passive",
        action="store_true",
        help="Capture native stack, open files, metadata, and summary without signaling Emacs (default).",
    )
    mode_group.add_argument(
        "--lisp",
        action="store_true",
        help="[sends SIGUSR2] Run passive capture, then arm `.req-<pid>.json` and send SIGUSR2 to dump Lisp state.",
    )
    mode_group.add_argument(
        "--recover",
        action="store_true",
        help="[sends SIGUSR2] Like --lisp, then invoke `(top-level)` after dumping (aborts active work).",
    )
    mode_group.add_argument(
        "--watchdog",
        action="store_true",
        help="Run one strictly passive liveness check tick (zero SIGUSR2 or unwind; silent when healthy).",
    )
    parser.add_argument("--pid", type=int, help="Target Emacs PID explicitly.")
    parser.add_argument("--socket", help="Target Emacs server socket path explicitly.")
    parser.add_argument(
        "--state-dir",
        default=default_state_dir(),
        help="State directory for bundles and lock/cooldown files.",
    )
    parser.add_argument(
        "--sample-seconds",
        type=int,
        default=DEFAULT_SAMPLE_SECONDS,
        help="Native sample duration in seconds on macOS (default: 3).",
    )
    parser.add_argument(
        "--no-notify",
        action="store_true",
        help="Suppress desktop notifications in --watchdog mode.",
    )
    return parser


def main(argv: Optional[Sequence[str]] = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    if args.sample_seconds < 1 or args.sample_seconds > 60:
        parser.error("--sample-seconds must be between 1 and 60")

    system_name = platform.system()
    clock = Clock(wall=time.time, monotonic=time.monotonic, sleep=time.sleep)

    if args.status:
        return run_status(args, system_name=system_name, clock=clock)
    if args.inspect is not None:
        return run_inspect(args)
    if args.watchdog:
        return run_watchdog(args, system_name=system_name, clock=clock)

    uid = os.getuid()
    target = discover_target(
        explicit_pid=args.pid,
        explicit_socket=args.socket,
        uid=uid,
        system_name=system_name,
    )
    if target is None:
        print("No eligible running Emacs process found.", file=sys.stderr)
        return 1

    if args.recover:
        mode = "recover"
        reason = "manual-recover"
        print(
            f"Warning: sending SIGUSR2 with unwind (`(top-level)`) to PID {target.pid}; "
            "active Lisp commands and timers will be aborted.",
            file=sys.stderr,
        )
    elif args.lisp:
        mode = "lisp"
        reason = "manual-lisp"
    else:
        mode = "passive"
        reason = "manual-passive"

    bundle_dir = capture_bundle(
        target,
        state_dir=args.state_dir,
        mode=mode,
        reason=reason,
        sample_seconds=args.sample_seconds,
        system_name=system_name,
        clock=clock,
    )
    print(bundle_dir)
    return 0


if __name__ == "__main__":
    sys.exit(main())
