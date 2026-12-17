#!/usr/bin/python3
"""Close the currently focused AeroSpace window (including borderless Kitty).

AeroSpace's built-in `close` command relies on AXCloseButton, which is null on
Kitty windows when `hide_window_decorations titlebar-and-corners` is enabled.
For Kitty, close the active OS window via `kitten @` (when a listen_on socket
exists) or by pressing Kitty's `Shell -> Close OS Window` menu bar item via
Accessibility APIs. For all other apps, delegate to `aerospace close`.
"""

from __future__ import annotations

import ctypes
import ctypes.util
import json
import os
import stat
import subprocess

AEROSPACE = "/usr/local/bin/aerospace"
KITTEN = "/Applications/kitty.app/Contents/MacOS/kitten"
KITTY_BUNDLE_ID = "net.kovidgoyal.kitty"
KITTY_RC_PREFIX = "/tmp/kitty-rc"
LOG_PATH = "/tmp/aerospace-close.log"
DEBUG = os.environ.get("AEROSPACE_CLOSE_DEBUG", "") == "1"


def log(msg: str) -> None:
    if not DEBUG:
        return
    try:
        with open(LOG_PATH, "a", encoding="utf-8") as f:
            f.write(msg + "\n")
    except OSError:
        pass


def run_cmd(cmd: list[str], timeout: float = 2.0) -> subprocess.CompletedProcess:
    return subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=timeout,
    )


def close_kitty_via_remote_control(pid: int) -> bool:
    sock_path = f"{KITTY_RC_PREFIX}-{pid}"
    try:
        st = os.stat(sock_path)
    except OSError:
        return False
    if not stat.S_ISSOCK(st.st_mode):
        return False

    res = run_cmd([
        KITTEN,
        "@",
        "--to",
        f"unix:{sock_path}",
        "action",
        "--no-response",
        "--match",
        "state:focused",
        "close_os_window",
    ])
    log(f"kitten rc pid={pid} rc={res.returncode} err={res.stderr.strip()!r}")
    return res.returncode == 0


def close_kitty_via_ax_menu(pid: int) -> bool:
    as_lib = ctypes.cdll.LoadLibrary(ctypes.util.find_library("ApplicationServices"))
    cf_lib = ctypes.cdll.LoadLibrary(ctypes.util.find_library("CoreFoundation"))

    c_void_p = ctypes.c_void_p
    c_int32 = ctypes.c_int32
    c_long = ctypes.c_long
    c_bool = ctypes.c_bool
    k_utf8 = 0x08000100

    cf_lib.CFStringCreateWithCString.argtypes = [c_void_p, ctypes.c_char_p, ctypes.c_uint32]
    cf_lib.CFStringCreateWithCString.restype = c_void_p
    cf_lib.CFStringGetCString.argtypes = [c_void_p, ctypes.c_char_p, c_long, ctypes.c_uint32]
    cf_lib.CFStringGetCString.restype = c_bool
    cf_lib.CFArrayGetCount.argtypes = [c_void_p]
    cf_lib.CFArrayGetCount.restype = c_long
    cf_lib.CFArrayGetValueAtIndex.argtypes = [c_void_p, c_long]
    cf_lib.CFArrayGetValueAtIndex.restype = c_void_p
    cf_lib.CFRelease.argtypes = [c_void_p]
    cf_lib.CFGetTypeID.argtypes = [c_void_p]
    cf_lib.CFGetTypeID.restype = ctypes.c_ulong
    cf_lib.CFStringGetTypeID.restype = ctypes.c_ulong
    cf_lib.CFArrayGetTypeID.restype = ctypes.c_ulong

    as_lib.AXUIElementCreateApplication.argtypes = [c_int32]
    as_lib.AXUIElementCreateApplication.restype = c_void_p
    as_lib.AXUIElementCopyAttributeValue.argtypes = [c_void_p, c_void_p, ctypes.POINTER(c_void_p)]
    as_lib.AXUIElementCopyAttributeValue.restype = c_int32
    as_lib.AXUIElementPerformAction.argtypes = [c_void_p, c_void_p]
    as_lib.AXUIElementPerformAction.restype = c_int32

    def cfstr(s: str) -> int:
        return cf_lib.CFStringCreateWithCString(None, s.encode("utf-8"), k_utf8)

    def pystr(cf: int | None) -> str | None:
        if not cf or cf_lib.CFGetTypeID(cf) != cf_lib.CFStringGetTypeID():
            return None
        buf = ctypes.create_string_buffer(1024)
        if cf_lib.CFStringGetCString(cf, buf, len(buf), k_utf8):
            return buf.value.decode("utf-8", errors="replace")
        return None

    def copy_attr(elem: int, name: str) -> int | None:
        key = cfstr(name)
        out = c_void_p()
        err = as_lib.AXUIElementCopyAttributeValue(elem, key, ctypes.byref(out))
        cf_lib.CFRelease(key)
        return out.value if err == 0 else None

    owned: list[int] = []

    def iter_cfarray(arr: int | None) -> list[int]:
        if not arr:
            return []
        owned.append(arr)
        if cf_lib.CFGetTypeID(arr) != cf_lib.CFArrayGetTypeID():
            return []
        return [cf_lib.CFArrayGetValueAtIndex(arr, i) for i in range(cf_lib.CFArrayGetCount(arr))]

    app = as_lib.AXUIElementCreateApplication(pid)
    if not app:
        return False

    try:
        menubar = copy_attr(app, "AXMenuBar")
        if not menubar:
            log(f"ax menu missing for pid={pid}")
            return False
        owned.append(menubar)
        for top_item in iter_cfarray(copy_attr(menubar, "AXChildren")):
            title_ref = copy_attr(top_item, "AXTitle")
            title = pystr(title_ref)
            if title_ref:
                cf_lib.CFRelease(title_ref)
            if title != "Shell":
                continue
            for submenu in iter_cfarray(copy_attr(top_item, "AXChildren")):
                for menu_item in iter_cfarray(copy_attr(submenu, "AXChildren")):
                    item_title_ref = copy_attr(menu_item, "AXTitle")
                    item_title = pystr(item_title_ref)
                    if item_title_ref:
                        cf_lib.CFRelease(item_title_ref)
                    if item_title == "Close OS Window":
                        press_str = cfstr("AXPress")
                        err = as_lib.AXUIElementPerformAction(menu_item, press_str)
                        cf_lib.CFRelease(press_str)
                        log(f"ax menu Close OS Window pid={pid} err={err}")
                        return err == 0
    finally:
        for ref in reversed(owned):
            cf_lib.CFRelease(ref)
        cf_lib.CFRelease(app)

    return False


def main() -> int:
    res = run_cmd([
        AEROSPACE,
        "list-windows",
        "--focused",
        "--format",
        "%{window-id}%{app-bundle-id}%{app-pid}",
        "--json",
    ])
    if res.returncode != 0 or not res.stdout.strip():
        log(f"skip: list-windows failed ({res.returncode}): {res.stderr.strip()}")
        return 0

    try:
        windows = json.loads(res.stdout)
    except json.JSONDecodeError as exc:
        log(f"skip: json error: {exc}")
        return 0

    if not windows:
        return 0

    focused = windows[0]
    win_id = focused.get("window-id")
    bundle_id = focused.get("app-bundle-id")
    app_pid = focused.get("app-pid")

    if bundle_id == KITTY_BUNDLE_ID and isinstance(app_pid, int):
        if close_kitty_via_remote_control(app_pid):
            return 0
        if close_kitty_via_ax_menu(app_pid):
            return 0

    if win_id is not None:
        close_res = run_cmd([AEROSPACE, "close", "--window-id", str(win_id)])
        log(f"aerospace close win={win_id} rc={close_res.returncode} err={close_res.stderr.strip()!r}")
        return close_res.returncode

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
