#!/usr/bin/python3
"""AeroSpace-aware focus-follows-mouse LaunchAgent.

Replaces AeroSpace's built-in focus-follows-mouse so pointer hover never
switches workspaces or snaps back onto corner-stashed windows:
  - Only considers windows on currently visible AeroSpace workspaces.
  - Subscribes to AeroSpace focus/workspace/monitor events and suppresses hover
    focus during transitions (including `move-mouse` cursor warps).
  - Respects Z-order (menus/popups/floating windows) and ignores active drags.
"""

from __future__ import annotations

import ctypes
import ctypes.util
import dataclasses
import json
import signal
import subprocess
import sys
import threading
import time

AEROSPACE = "/usr/local/bin/aerospace"
K_CF_UTF8 = 0x08000100
# kCGWindowListOptionOnScreenOnly (1) | kCGWindowListExcludeDesktopElements (16)
K_CG_ONSCREEN_WINDOWS = 17
K_CG_EVENT_SOURCE_COMBINED = 0

POLL_INTERVAL_SECS = 0.035
HOVER_SETTLE_SECS = 0.035
CONTINUOUS_MOVE_CHECK_SECS = 0.080
WORKSPACE_COOLDOWN_SECS = 0.250
FOCUS_COOLDOWN_SECS = 0.150
SELF_FOCUS_TRACK_SECS = 0.300
MIN_WINDOW_EXTENT_PX = 2.0


class CGPoint(ctypes.Structure):
    _fields_ = [("x", ctypes.c_double), ("y", ctypes.c_double)]


class CGSize(ctypes.Structure):
    _fields_ = [("width", ctypes.c_double), ("height", ctypes.c_double)]


class CGRect(ctypes.Structure):
    _fields_ = [("origin", CGPoint), ("size", CGSize)]


@dataclasses.dataclass(frozen=True)
class CGWindowInfo:
    """On-screen window frame and stacking metadata from CoreGraphics."""

    layer: int
    window_id: int
    x: float
    y: float
    width: float
    height: float


@dataclasses.dataclass
class FocusState:
    """Shared state synchronized between the AeroSpace event stream and pointer loop."""

    lock: threading.Lock = dataclasses.field(default_factory=threading.Lock)
    focused_window_id: int | None = None
    focused_workspace: str = ""
    suppress_until: float = 0.0
    reset_mouse_anchor: bool = False
    last_self_focused_wid: int | None = None
    self_focus_until: float = 0.0


def _load_cg_cf():
    cg = ctypes.cdll.LoadLibrary(ctypes.util.find_library("CoreGraphics"))
    cf = ctypes.cdll.LoadLibrary(ctypes.util.find_library("CoreFoundation"))

    cf.CFStringCreateWithCString.argtypes = [ctypes.c_void_p, ctypes.c_char_p, ctypes.c_uint32]
    cf.CFStringCreateWithCString.restype = ctypes.c_void_p
    cf.CFArrayGetCount.argtypes = [ctypes.c_void_p]
    cf.CFArrayGetCount.restype = ctypes.c_long
    cf.CFArrayGetValueAtIndex.argtypes = [ctypes.c_void_p, ctypes.c_long]
    cf.CFArrayGetValueAtIndex.restype = ctypes.c_void_p
    cf.CFDictionaryGetValue.argtypes = [ctypes.c_void_p, ctypes.c_void_p]
    cf.CFDictionaryGetValue.restype = ctypes.c_void_p
    cf.CFNumberGetValue.argtypes = [ctypes.c_void_p, ctypes.c_int32, ctypes.c_void_p]
    cf.CFNumberGetValue.restype = ctypes.c_bool
    cf.CFRelease.argtypes = [ctypes.c_void_p]

    cg.CGEventCreate.argtypes = [ctypes.c_void_p]
    cg.CGEventCreate.restype = ctypes.c_void_p
    cg.CGEventGetLocation.argtypes = [ctypes.c_void_p]
    cg.CGEventGetLocation.restype = CGPoint
    cg.CGEventSourceButtonState.argtypes = [ctypes.c_int32, ctypes.c_uint32]
    cg.CGEventSourceButtonState.restype = ctypes.c_bool
    cg.CGWindowListCopyWindowInfo.argtypes = [ctypes.c_uint32, ctypes.c_uint32]
    cg.CGWindowListCopyWindowInfo.restype = ctypes.c_void_p
    cg.CGRectMakeWithDictionaryRepresentation.argtypes = [ctypes.c_void_p, ctypes.POINTER(CGRect)]
    cg.CGRectMakeWithDictionaryRepresentation.restype = ctypes.c_bool

    return cg, cf


def _cfstr(cf, text: str) -> int:
    return cf.CFStringCreateWithCString(None, text.encode("utf-8"), K_CF_UTF8)


def current_cursor_pos(cg, cf) -> tuple[float, float] | None:
    """Return current global cursor coordinates (x, y) in CoreGraphics space."""
    ev = cg.CGEventCreate(None)
    if not ev:
        return None
    try:
        pt = cg.CGEventGetLocation(ev)
        return pt.x, pt.y
    finally:
        cf.CFRelease(ev)


def any_mouse_button_pressed(cg) -> bool:
    """Return True while primary, secondary, or middle mouse button is held down."""
    for button in (0, 1, 2):
        if cg.CGEventSourceButtonState(K_CG_EVENT_SOURCE_COMBINED, button):
            return True
    return False


def list_cg_windows(cg, cf, keys: tuple[int, int, int]) -> list[CGWindowInfo]:
    """Return on-screen windows in front-to-back Z-order."""
    arr = cg.CGWindowListCopyWindowInfo(K_CG_ONSCREEN_WINDOWS, 0)
    if not arr:
        return []
    k_num, k_layer, k_bounds = keys
    result: list[CGWindowInfo] = []
    try:
        count = cf.CFArrayGetCount(arr)
        for i in range(count):
            entry = cf.CFArrayGetValueAtIndex(arr, i)
            if not entry:
                continue
            num_ref = cf.CFDictionaryGetValue(entry, k_num)
            layer_ref = cf.CFDictionaryGetValue(entry, k_layer)
            bounds_ref = cf.CFDictionaryGetValue(entry, k_bounds)
            if not (num_ref and layer_ref and bounds_ref):
                continue

            num = ctypes.c_int64()
            layer = ctypes.c_int32()
            rect = CGRect()
            # kCFNumberSInt64Type = 4, kCFNumberSInt32Type = 3
            if not (
                cf.CFNumberGetValue(num_ref, 4, ctypes.byref(num))
                and cf.CFNumberGetValue(layer_ref, 3, ctypes.byref(layer))
                and cg.CGRectMakeWithDictionaryRepresentation(bounds_ref, ctypes.byref(rect))
            ):
                continue

            result.append(
                CGWindowInfo(
                    layer=int(layer.value),
                    window_id=int(num.value),
                    x=float(rect.origin.x),
                    y=float(rect.origin.y),
                    width=float(rect.size.width),
                    height=float(rect.size.height),
                )
            )
    finally:
        cf.CFRelease(arr)
    return result


def parse_aerospace_visible_windows(lines: list[str]) -> dict[int, str]:
    """Parse `%{workspace-is-visible}\\t%{window-id}\\t%{window-title}` into {wid: title}."""
    visible: dict[int, str] = {}
    for line in lines:
        parts = line.split("\t", 2)
        if len(parts) < 2 or parts[0].strip() != "true":
            continue
        try:
            wid = int(parts[1].strip())
        except ValueError:
            continue
        title = parts[2].strip() if len(parts) >= 3 else ""
        visible[wid] = title
    return visible


def resolve_target_window(
    cursor_x: float,
    cursor_y: float,
    visible_windows: dict[int, str],
    cg_windows: list[CGWindowInfo],
) -> int | None:
    """Find the topmost visible-workspace window under `(cursor_x, cursor_y)`.

    Returns None when:
      - a `rofi-popup` picker is currently visible,
      - the cursor sits over menu/overlay chrome (`layer != 0`),
      - the topmost normal window under the cursor is not in `visible_windows`
        (e.g., an unmanaged popup or a corner-stashed hidden-workspace window), or
      - no visible-workspace window covers the cursor.
    """
    if not visible_windows:
        return None
    if any(title.startswith("rofi-popup") for title in visible_windows.values()):
        return None

    for win in cg_windows:
        if win.width <= MIN_WINDOW_EXTENT_PX or win.height <= MIN_WINDOW_EXTENT_PX:
            continue
        if not (
            win.x <= cursor_x < win.x + win.width
            and win.y <= cursor_y < win.y + win.height
        ):
            continue
        if win.layer != 0:
            return None
        if win.window_id in visible_windows:
            return win.window_id
        return None

    return None


def apply_aerospace_event(state: FocusState, event: dict, now: float) -> None:
    """Update shared cooldown/focus state from an `aerospace subscribe` JSON event."""
    kind = event.get("_event")
    with state.lock:
        if kind == "focused-workspace-changed":
            prev_ws = str(event.get("prevWorkspace") or "")
            curr_ws = str(event.get("workspace") or "")
            state.focused_workspace = curr_ws
            if prev_ws != curr_ws:
                state.suppress_until = max(state.suppress_until, now + WORKSPACE_COOLDOWN_SECS)
                state.reset_mouse_anchor = True
        elif kind == "focused-monitor-changed":
            state.suppress_until = max(state.suppress_until, now + WORKSPACE_COOLDOWN_SECS)
            state.reset_mouse_anchor = True
        elif kind == "focus-changed":
            raw_wid = event.get("windowId")
            wid = int(raw_wid) if isinstance(raw_wid, int) else None
            ws = str(event.get("workspace") or "")
            state.focused_window_id = wid
            if ws:
                state.focused_workspace = ws

            is_self_triggered = (
                wid is not None
                and wid == state.last_self_focused_wid
                and now <= state.self_focus_until
            )
            if is_self_triggered:
                state.last_self_focused_wid = None
            else:
                state.suppress_until = max(state.suppress_until, now + FOCUS_COOLDOWN_SECS)
                state.reset_mouse_anchor = True


def _run_aerospace_lines(args: list[str], timeout: float = 0.5) -> list[str] | None:
    try:
        proc = subprocess.run(
            [AEROSPACE, *args],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=timeout,
            check=False,
        )
    except Exception:
        return None
    if proc.returncode != 0:
        return None
    return [line for line in proc.stdout.splitlines() if line.strip()]


def _subscriber_loop(state: FocusState, stop_event: threading.Event) -> None:
    cmd = [
        AEROSPACE,
        "subscribe",
        "focused-workspace-changed",
        "focused-monitor-changed",
        "focus-changed",
    ]
    while not stop_event.is_set():
        proc: subprocess.Popen[str] | None = None
        try:
            proc = subprocess.Popen(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                text=True,
                bufsize=1,
            )
            assert proc.stdout is not None
            for raw_line in proc.stdout:
                if stop_event.is_set():
                    break
                line = raw_line.strip()
                if not line:
                    continue
                try:
                    event = json.loads(line)
                except json.JSONDecodeError:
                    continue
                apply_aerospace_event(state, event, time.monotonic())
        except Exception:
            pass
        finally:
            if proc is not None and proc.poll() is None:
                proc.terminate()
                try:
                    proc.wait(timeout=1.0)
                except subprocess.TimeoutExpired:
                    proc.kill()
        if not stop_event.is_set():
            stop_event.wait(1.0)


def _evaluate_hover_focus(
    cg,
    cf,
    keys: tuple[int, int, int],
    state: FocusState,
    cursor_x: float,
    cursor_y: float,
) -> None:
    if any_mouse_button_pressed(cg):
        return

    lines = _run_aerospace_lines([
        "list-windows",
        "--monitor",
        "all",
        "--format",
        "%{workspace-is-visible}\t%{window-id}\t%{window-title}",
    ])
    if lines is None:
        return

    visible_windows = parse_aerospace_visible_windows(lines)
    cg_windows = list_cg_windows(cg, cf, keys)
    target_wid = resolve_target_window(cursor_x, cursor_y, visible_windows, cg_windows)
    if target_wid is None:
        return

    focused_lines = _run_aerospace_lines([
        "list-windows",
        "--focused",
        "--format",
        "%{window-id}",
    ])
    focused_wid: int | None = None
    if focused_lines:
        try:
            focused_wid = int(focused_lines[0].strip())
        except ValueError:
            focused_wid = None

    with state.lock:
        if time.monotonic() < state.suppress_until or state.reset_mouse_anchor:
            return
        known_focused = focused_wid if focused_wid is not None else state.focused_window_id
        if target_wid == known_focused:
            return
        state.last_self_focused_wid = target_wid
        state.self_focus_until = time.monotonic() + SELF_FOCUS_TRACK_SECS

    _run_aerospace_lines(["focus", "--window-id", str(target_wid)])


def run_daemon() -> int:
    """Run the focus-follows-mouse loop until SIGINT/SIGTERM."""
    cg, cf = _load_cg_cf()
    keys = (
        _cfstr(cf, "kCGWindowNumber"),
        _cfstr(cf, "kCGWindowLayer"),
        _cfstr(cf, "kCGWindowBounds"),
    )

    state = FocusState()
    stop_event = threading.Event()

    def _handle_sig(_signum, _frame) -> None:
        stop_event.set()

    signal.signal(signal.SIGTERM, _handle_sig)
    signal.signal(signal.SIGINT, _handle_sig)

    sub_thread = threading.Thread(
        target=_subscriber_loop,
        args=(state, stop_event),
        daemon=True,
    )
    sub_thread.start()

    last_pos: tuple[float, float] | None = current_cursor_pos(cg, cf)
    pending_since: float | None = None
    moving_since: float | None = None

    try:
        while not stop_event.is_set():
            stop_event.wait(POLL_INTERVAL_SECS)
            if stop_event.is_set():
                break

            now = time.monotonic()
            pos = current_cursor_pos(cg, cf)
            if pos is None:
                continue

            with state.lock:
                suppressed = now < state.suppress_until
                reset_anchor = state.reset_mouse_anchor
                if reset_anchor and not suppressed:
                    state.reset_mouse_anchor = False

            if suppressed or reset_anchor:
                last_pos = pos
                pending_since = None
                moving_since = None
                continue

            moved = (
                last_pos is None
                or abs(pos[0] - last_pos[0]) >= 1.0
                or abs(pos[1] - last_pos[1]) >= 1.0
            )
            if moved:
                last_pos = pos
                pending_since = now
                if moving_since is None:
                    moving_since = now
                if now - moving_since < CONTINUOUS_MOVE_CHECK_SECS:
                    continue
                moving_since = now
                pending_since = None
            else:
                moving_since = None
                if pending_since is None:
                    continue
                if now - pending_since < HOVER_SETTLE_SECS:
                    continue
                pending_since = None

            _evaluate_hover_focus(cg, cf, keys, state, pos[0], pos[1])
    finally:
        stop_event.set()
        for key in keys:
            cf.CFRelease(key)
    return 0


if __name__ == "__main__":
    raise SystemExit(run_daemon())
