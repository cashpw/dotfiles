#!/usr/bin/python3
"""Launch a borderless kitty rofi-popup window centered on the active display."""

from __future__ import annotations

import argparse
import ctypes
import ctypes.util
import subprocess
import sys
import time

AEROSPACE = "/usr/local/bin/aerospace"
KITTY = "/Applications/kitty.app/Contents/MacOS/kitty"
K_CF_UTF8 = 0x08000100
K_AX_CGPOINT = 1
K_AX_CGSIZE = 2
K_CG_WINDOW_LIST_INCLUDING_WINDOW = 8
EST_CELL_WIDTH_PX = 10
EST_CELL_HEIGHT_PX = 24
WINDOW_PADDING_PX = 10


class CGPoint(ctypes.Structure):
    _fields_ = [("x", ctypes.c_double), ("y", ctypes.c_double)]


class CGSize(ctypes.Structure):
    _fields_ = [("width", ctypes.c_double), ("height", ctypes.c_double)]


class CGRect(ctypes.Structure):
    _fields_ = [("origin", CGPoint), ("size", CGSize)]


def _load_macos_libs():
    cg = ctypes.cdll.LoadLibrary(ctypes.util.find_library("CoreGraphics"))
    cf = ctypes.cdll.LoadLibrary(ctypes.util.find_library("CoreFoundation"))
    ax = ctypes.cdll.LoadLibrary(ctypes.util.find_library("ApplicationServices"))

    cf.CFStringCreateWithCString.argtypes = [ctypes.c_void_p, ctypes.c_char_p, ctypes.c_uint32]
    cf.CFStringCreateWithCString.restype = ctypes.c_void_p
    cf.CFArrayGetCount.argtypes = [ctypes.c_void_p]
    cf.CFArrayGetCount.restype = ctypes.c_long
    cf.CFArrayGetValueAtIndex.argtypes = [ctypes.c_void_p, ctypes.c_long]
    cf.CFArrayGetValueAtIndex.restype = ctypes.c_void_p
    cf.CFDictionaryGetValue.argtypes = [ctypes.c_void_p, ctypes.c_void_p]
    cf.CFDictionaryGetValue.restype = ctypes.c_void_p
    cf.CFRelease.argtypes = [ctypes.c_void_p]

    cg.CGMainDisplayID.restype = ctypes.c_uint32
    cg.CGDisplayBounds.argtypes = [ctypes.c_uint32]
    cg.CGDisplayBounds.restype = CGRect
    cg.CGGetDisplaysWithPoint.argtypes = [
        CGPoint,
        ctypes.c_uint32,
        ctypes.POINTER(ctypes.c_uint32),
        ctypes.POINTER(ctypes.c_uint32),
    ]
    cg.CGGetDisplaysWithPoint.restype = ctypes.c_int32
    cg.CGWindowListCopyWindowInfo.argtypes = [ctypes.c_uint32, ctypes.c_uint32]
    cg.CGWindowListCopyWindowInfo.restype = ctypes.c_void_p
    cg.CGRectMakeWithDictionaryRepresentation.argtypes = [ctypes.c_void_p, ctypes.POINTER(CGRect)]
    cg.CGRectMakeWithDictionaryRepresentation.restype = ctypes.c_bool
    cg.CGEventCreate.argtypes = [ctypes.c_void_p]
    cg.CGEventCreate.restype = ctypes.c_void_p
    cg.CGEventGetLocation.argtypes = [ctypes.c_void_p]
    cg.CGEventGetLocation.restype = CGPoint

    ax.AXUIElementCreateApplication.argtypes = [ctypes.c_int32]
    ax.AXUIElementCreateApplication.restype = ctypes.c_void_p
    ax.AXUIElementCopyAttributeValue.argtypes = [
        ctypes.c_void_p,
        ctypes.c_void_p,
        ctypes.POINTER(ctypes.c_void_p),
    ]
    ax.AXUIElementCopyAttributeValue.restype = ctypes.c_int32
    ax.AXUIElementSetAttributeValue.argtypes = [
        ctypes.c_void_p,
        ctypes.c_void_p,
        ctypes.c_void_p,
    ]
    ax.AXUIElementSetAttributeValue.restype = ctypes.c_int32
    ax.AXValueCreate.argtypes = [ctypes.c_int32, ctypes.c_void_p]
    ax.AXValueCreate.restype = ctypes.c_void_p
    ax.AXValueGetValue.argtypes = [ctypes.c_void_p, ctypes.c_int32, ctypes.c_void_p]
    ax.AXValueGetValue.restype = ctypes.c_bool

    return cg, cf, ax


def compute_centered_origin(
    display_x: float,
    display_y: float,
    display_w: float,
    display_h: float,
    win_w: float,
    win_h: float,
) -> tuple[int, int]:
    """Compute top-left (x, y) centering a window of (win_w, win_h) inside display bounds."""
    x = round(display_x + (display_w - win_w) / 2.0)
    y = round(display_y + (display_h - win_h) / 2.0)
    return x, y


def estimate_popup_size(cols: int, rows: int, padding: int = WINDOW_PADDING_PX) -> tuple[int, int]:
    """Estimate kitty popup pixel dimensions before window creation to minimize jump."""
    return cols * EST_CELL_WIDTH_PX + 2 * padding, rows * EST_CELL_HEIGHT_PX + 2 * padding


def _cfstr(cf, text: str) -> int:
    return cf.CFStringCreateWithCString(None, text.encode("utf-8"), K_CF_UTF8)


def _display_for_point(cg, point: CGPoint) -> int | None:
    display_id = ctypes.c_uint32()
    count = ctypes.c_uint32()
    err = cg.CGGetDisplaysWithPoint(point, 1, ctypes.byref(display_id), ctypes.byref(count))
    if err == 0 and count.value >= 1:
        return display_id.value
    return None


def _active_display_bounds(cg, cf, orig_win_id: int | None) -> tuple[float, float, float, float]:
    display_id: int | None = None

    if orig_win_id is not None:
        arr = cg.CGWindowListCopyWindowInfo(K_CG_WINDOW_LIST_INCLUDING_WINDOW, orig_win_id)
        if arr:
            try:
                if cf.CFArrayGetCount(arr) > 0:
                    info = cf.CFArrayGetValueAtIndex(arr, 0)
                    key = _cfstr(cf, "kCGWindowBounds")
                    bdict = cf.CFDictionaryGetValue(info, key)
                    cf.CFRelease(key)
                    if bdict:
                        rect = CGRect()
                        if cg.CGRectMakeWithDictionaryRepresentation(bdict, ctypes.byref(rect)):
                            center = CGPoint(
                                rect.origin.x + rect.size.width / 2.0,
                                rect.origin.y + rect.size.height / 2.0,
                            )
                            display_id = _display_for_point(cg, center)
            finally:
                cf.CFRelease(arr)

    if display_id is None:
        ev = cg.CGEventCreate(None)
        if ev:
            try:
                display_id = _display_for_point(cg, cg.CGEventGetLocation(ev))
            finally:
                cf.CFRelease(ev)

    if display_id is None:
        display_id = cg.CGMainDisplayID()

    bounds = cg.CGDisplayBounds(display_id)
    return bounds.origin.x, bounds.origin.y, bounds.size.width, bounds.size.height


def _aerospace_layout_for_pid(pid: int) -> tuple[bool, str]:
    try:
        res = subprocess.run(
            [AEROSPACE, "list-windows", "--monitor", "all", "--pid", str(pid), "--format", "%{window-layout}"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=0.5,
        )
    except Exception:
        return False, ""
    if res.returncode != 0:
        return False, ""
    return True, res.stdout.strip()


def _copy_ax_attr(cf, ax, elem: int, attr_name: str) -> int | None:
    key = _cfstr(cf, attr_name)
    out = ctypes.c_void_p()
    err = ax.AXUIElementCopyAttributeValue(elem, key, ctypes.byref(out))
    cf.CFRelease(key)
    return out.value if err == 0 and out.value else None


def _center_first_ax_window(
    cf,
    ax,
    pid: int,
    display_bounds: tuple[float, float, float, float],
) -> bool:
    """Center the first OS window belonging to `pid` via Accessibility. Returns True if found."""
    app = ax.AXUIElementCreateApplication(pid)
    if not app:
        return False
    try:
        wins_ref = _copy_ax_attr(cf, ax, app, "AXWindows")
        if not wins_ref:
            return False
        try:
            if cf.CFArrayGetCount(wins_ref) <= 0:
                return False
            win = cf.CFArrayGetValueAtIndex(wins_ref, 0)
            if not win:
                return False

            pos_ref = _copy_ax_attr(cf, ax, win, "AXPosition")
            size_ref = _copy_ax_attr(cf, ax, win, "AXSize")
            if not pos_ref or not size_ref:
                if pos_ref:
                    cf.CFRelease(pos_ref)
                if size_ref:
                    cf.CFRelease(size_ref)
                return False

            pos, size = CGPoint(), CGSize()
            ok_pos = ax.AXValueGetValue(pos_ref, K_AX_CGPOINT, ctypes.byref(pos))
            ok_size = ax.AXValueGetValue(size_ref, K_AX_CGSIZE, ctypes.byref(size))
            cf.CFRelease(pos_ref)
            cf.CFRelease(size_ref)
            if not (ok_pos and ok_size) or size.width <= 0 or size.height <= 0:
                return False

            tx, ty = compute_centered_origin(*display_bounds, size.width, size.height)
            if abs(pos.x - tx) > 1.0 or abs(pos.y - ty) > 1.0:
                target = CGPoint(float(tx), float(ty))
                val = ax.AXValueCreate(K_AX_CGPOINT, ctypes.byref(target))
                if val:
                    key = _cfstr(cf, "AXPosition")
                    ax.AXUIElementSetAttributeValue(win, key, val)
                    cf.CFRelease(key)
                    cf.CFRelease(val)
            return True
        finally:
            cf.CFRelease(wins_ref)
    finally:
        cf.CFRelease(app)


def _center_window_when_ready(
    cf,
    ax,
    proc: subprocess.Popen,
    display_bounds: tuple[float, float, float, float],
    timeout_secs: float = 0.8,
) -> None:
    deadline = time.monotonic() + timeout_secs
    aerospace_deadline = time.monotonic() + 0.5
    aerospace_alive = True

    while time.monotonic() < deadline:
        if proc.poll() is not None:
            return

        if aerospace_alive and time.monotonic() < aerospace_deadline:
            ok, layout = _aerospace_layout_for_pid(proc.pid)
            if not ok:
                aerospace_alive = False
            elif layout != "floating":
                time.sleep(0.015)
                continue

        if _center_first_ax_window(cf, ax, proc.pid, display_bounds):
            return

        time.sleep(0.015)


def parse_args(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--title", required=True, help="Kitty OS window title")
    parser.add_argument("--cols", type=int, default=92, help="Initial window width in cells")
    parser.add_argument("--rows", type=int, default=22, help="Initial window height in cells")
    parser.add_argument("--orig-win", default="", help="Previously focused AeroSpace window ID")
    parser.add_argument("cmd", nargs=argparse.REMAINDER, help="Command to run inside kitty")
    args = parser.parse_args(argv)
    if args.cmd and args.cmd[0] == "--":
        args.cmd = args.cmd[1:]
    if not args.cmd:
        parser.error("missing command after --")
    return args


def main(argv: list[str]) -> int:
    args = parse_args(argv)
    orig_win_id = int(args.orig_win) if args.orig_win.isdigit() else None

    cg, cf, ax = _load_macos_libs()
    display_bounds = _active_display_bounds(cg, cf, orig_win_id)
    est_w, est_h = estimate_popup_size(args.cols, args.rows)
    est_x, est_y = compute_centered_origin(*display_bounds, est_w, est_h)

    kitty_cmd = [
        KITTY,
        "--title", args.title,
        "-o", "remember_window_size=no",
        "-o", "remember_window_position=no",
        "--position", f"{est_x}x{est_y}",
        "-o", f"initial_window_width={args.cols}c",
        "-o", f"initial_window_height={args.rows}c",
        "-o", f"window_padding_width={WINDOW_PADDING_PX}",
        "-o", "macos_titlebar_color=#1d1f21",
        "-o", "macos_show_window_title_in=none",
        "-o", "hide_window_decorations=titlebar-and-corners",
        "-o", "macos_quit_when_last_window_closed=yes",
        "-o", "background=#1d1f21",
        "-o", "foreground=#c5c8c6",
        "-o", "confirm_os_window_close=0",
        *args.cmd,
    ]
    proc = subprocess.Popen(kitty_cmd)
    _center_window_when_ready(cf, ax, proc, display_bounds)
    return proc.wait()


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
