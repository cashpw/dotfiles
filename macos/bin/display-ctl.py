#!/usr/bin/python3
"""macOS display control helper using built-in CoreGraphics (zero third-party deps).

Commands:
  display-ctl.py status
      List online displays, bounds, primary flag, current mode, and available modes.

  display-ctl.py safe [--hz 60]
      Immediately make Built-in display Primary (0,0), extend external display to
      the right, and optionally lower external display refresh rate (e.g. 60 or 30 Hz)
      so bandwidth-limited USB-C hubs sync cleanly while keeping windows on the laptop.

  display-ctl.py set-ext [--hz 60] [--width W --height H] [--hidpi] [--primary]
      Configure the external display mode (prefers HiDPI / highest pixel density
      matching the requested Hz/size) and optionally make it Primary (0,0).

  display-ctl.py wait-and-fix [--hz 60] [--timeout 120]
      Wait for an external display to appear, immediately keep Built-in as Primary
      and switch the external display to --hz (default 60Hz), then print its modes.
"""

import argparse
import ctypes
import ctypes.util
import subprocess
import sys
import time

cg = ctypes.CDLL(ctypes.util.find_library("CoreGraphics"))
cf = ctypes.CDLL(ctypes.util.find_library("CoreFoundation"))


class CGPoint(ctypes.Structure):
    _fields_ = [("x", ctypes.c_double), ("y", ctypes.c_double)]


class CGSize(ctypes.Structure):
    _fields_ = [("width", ctypes.c_double), ("height", ctypes.c_double)]


class CGRect(ctypes.Structure):
    _fields_ = [("origin", CGPoint), ("size", CGSize)]


# CoreFoundation signatures
cf.CFArrayGetCount.argtypes = [ctypes.c_void_p]
cf.CFArrayGetCount.restype = ctypes.c_long
cf.CFArrayGetValueAtIndex.argtypes = [ctypes.c_void_p, ctypes.c_long]
cf.CFArrayGetValueAtIndex.restype = ctypes.c_void_p
cf.CFRelease.argtypes = [ctypes.c_void_p]
cf.CFRelease.restype = None
cf.CFStringCreateWithCString.argtypes = [ctypes.c_void_p, ctypes.c_char_p, ctypes.c_uint32]
cf.CFStringCreateWithCString.restype = ctypes.c_void_p
cf.CFDictionaryCreate.argtypes = [
    ctypes.c_void_p,
    ctypes.POINTER(ctypes.c_void_p),
    ctypes.POINTER(ctypes.c_void_p),
    ctypes.c_long,
    ctypes.c_void_p,
    ctypes.c_void_p,
]
cf.CFDictionaryCreate.restype = ctypes.c_void_p

kCGDisplayShowDuplicateLowResolutionModes = ctypes.c_void_p.in_dll(
    cg, "kCGDisplayShowDuplicateLowResolutionModes"
)
kCFBooleanTrue = ctypes.c_void_p.in_dll(cf, "kCFBooleanTrue")
kCFTypeDictionaryKeyCallBacks = ctypes.c_void_p.in_dll(cf, "kCFTypeDictionaryKeyCallBacks")
kCFTypeDictionaryValueCallBacks = ctypes.c_void_p.in_dll(cf, "kCFTypeDictionaryValueCallBacks")


def _all_modes_options():
    keys = (ctypes.c_void_p * 1)(kCGDisplayShowDuplicateLowResolutionModes)
    vals = (ctypes.c_void_p * 1)(kCFBooleanTrue)
    return cf.CFDictionaryCreate(
        None,
        keys,
        vals,
        1,
        ctypes.byref(kCFTypeDictionaryKeyCallBacks),
        ctypes.byref(kCFTypeDictionaryValueCallBacks),
    )

# CoreGraphics signatures
cg.CGGetOnlineDisplayList.argtypes = [
    ctypes.c_uint32,
    ctypes.POINTER(ctypes.c_uint32),
    ctypes.POINTER(ctypes.c_uint32),
]
cg.CGGetOnlineDisplayList.restype = ctypes.c_int32
cg.CGMainDisplayID.restype = ctypes.c_uint32
cg.CGDisplayIsBuiltin.argtypes = [ctypes.c_uint32]
cg.CGDisplayIsBuiltin.restype = ctypes.c_bool
cg.CGDisplayIsInMirrorSet.argtypes = [ctypes.c_uint32]
cg.CGDisplayIsInMirrorSet.restype = ctypes.c_bool
cg.CGDisplayBounds.argtypes = [ctypes.c_uint32]
cg.CGDisplayBounds.restype = CGRect

cg.CGDisplayCopyDisplayMode.argtypes = [ctypes.c_uint32]
cg.CGDisplayCopyDisplayMode.restype = ctypes.c_void_p
cg.CGDisplayCopyAllDisplayModes.argtypes = [ctypes.c_uint32, ctypes.c_void_p]
cg.CGDisplayCopyAllDisplayModes.restype = ctypes.c_void_p

cg.CGDisplayModeGetWidth.argtypes = [ctypes.c_void_p]
cg.CGDisplayModeGetWidth.restype = ctypes.c_size_t
cg.CGDisplayModeGetHeight.argtypes = [ctypes.c_void_p]
cg.CGDisplayModeGetHeight.restype = ctypes.c_size_t
cg.CGDisplayModeGetPixelWidth.argtypes = [ctypes.c_void_p]
cg.CGDisplayModeGetPixelWidth.restype = ctypes.c_size_t
cg.CGDisplayModeGetPixelHeight.argtypes = [ctypes.c_void_p]
cg.CGDisplayModeGetPixelHeight.restype = ctypes.c_size_t
cg.CGDisplayModeGetRefreshRate.argtypes = [ctypes.c_void_p]
cg.CGDisplayModeGetRefreshRate.restype = ctypes.c_double
cg.CGDisplayModeIsUsableForDesktopGUI.argtypes = [ctypes.c_void_p]
cg.CGDisplayModeIsUsableForDesktopGUI.restype = ctypes.c_bool
cg.CGDisplayModeRelease.argtypes = [ctypes.c_void_p]
cg.CGDisplayModeRelease.restype = None

cg.CGBeginDisplayConfiguration.argtypes = [ctypes.POINTER(ctypes.c_void_p)]
cg.CGBeginDisplayConfiguration.restype = ctypes.c_int32
cg.CGConfigureDisplayOrigin.argtypes = [ctypes.c_void_p, ctypes.c_uint32, ctypes.c_int32, ctypes.c_int32]
cg.CGConfigureDisplayOrigin.restype = ctypes.c_int32
cg.CGConfigureDisplayWithDisplayMode.argtypes = [
    ctypes.c_void_p,
    ctypes.c_uint32,
    ctypes.c_void_p,
    ctypes.c_void_p,
]
cg.CGConfigureDisplayWithDisplayMode.restype = ctypes.c_int32
cg.CGCompleteDisplayConfiguration.argtypes = [ctypes.c_void_p, ctypes.c_uint32]
cg.CGCompleteDisplayConfiguration.restype = ctypes.c_int32
cg.CGCancelDisplayConfiguration.argtypes = [ctypes.c_void_p]
cg.CGCancelDisplayConfiguration.restype = ctypes.c_int32

K_CG_CONFIGURE_PERMANENTLY = 2


def get_displays():
    arr = (ctypes.c_uint32 * 16)()
    count = ctypes.c_uint32(0)
    cg.CGGetOnlineDisplayList(16, arr, ctypes.byref(count))
    return [arr[i] for i in range(count.value)]


def mode_info(mode_ptr):
    w = cg.CGDisplayModeGetWidth(mode_ptr)
    h = cg.CGDisplayModeGetHeight(mode_ptr)
    pw = cg.CGDisplayModeGetPixelWidth(mode_ptr)
    ph = cg.CGDisplayModeGetPixelHeight(mode_ptr)
    hz = cg.CGDisplayModeGetRefreshRate(mode_ptr)
    usable = cg.CGDisplayModeIsUsableForDesktopGUI(mode_ptr)
    return {
        "ptr": mode_ptr,
        "w": w,
        "h": h,
        "pw": pw,
        "ph": ph,
        "hz": round(hz, 2),
        "hidpi": pw > w,
        "usable": usable,
    }


def list_modes(did):
    opts = _all_modes_options()
    modes_arr = cg.CGDisplayCopyAllDisplayModes(did, opts)
    cf.CFRelease(opts)
    if not modes_arr:
        return None, []
    n = cf.CFArrayGetCount(modes_arr)
    out = []
    for i in range(n):
        ptr = cf.CFArrayGetValueAtIndex(modes_arr, i)
        if ptr:
            out.append(mode_info(ptr))
    return modes_arr, out


def current_mode(did):
    ptr = cg.CGDisplayCopyDisplayMode(did)
    if not ptr:
        return None
    info = mode_info(ptr)
    cg.CGDisplayModeRelease(ptr)
    return info


def split_displays():
    builtin_id = None
    ext_ids = []
    for did in get_displays():
        if cg.CGDisplayIsBuiltin(did):
            builtin_id = did
        else:
            ext_ids.append(did)
    return builtin_id, ext_ids


def print_status(show_modes=True):
    main_id = cg.CGMainDisplayID()
    dids = get_displays()
    print(f"Online displays: {len(dids)} (Main ID: {main_id})")
    for did in dids:
        r = cg.CGDisplayBounds(did)
        cur = current_mode(did)
        builtin = cg.CGDisplayIsBuiltin(did)
        mirror = cg.CGDisplayIsInMirrorSet(did)
        cur_s = (
            f"{cur['w']}x{cur['h']} (px {cur['pw']}x{cur['ph']} @ {cur['hz']}Hz{' HiDPI' if cur['hidpi'] else ''})"
            if cur
            else "unknown"
        )
        print(
            f"  ID={did} builtin={builtin} main={did == main_id} mirror={mirror} "
            f"origin=({r.origin.x:.0f},{r.origin.y:.0f}) cur={cur_s}"
        )
        if show_modes and not builtin:
            arr, modes = list_modes(did)
            if arr:
                seen = set()
                print("    Available desktop modes:")
                for m in sorted(modes, key=lambda x: (-x["w"], -x["hz"], -x["pw"])):
                    if not m["usable"]:
                        continue
                    key = (m["w"], m["h"], m["pw"], m["ph"], m["hz"])
                    if key in seen:
                        continue
                    seen.add(key)
                    tag = " HiDPI" if m["hidpi"] else ""
                    print(f"      {m['w']}x{m['h']} (px {m['pw']}x{m['ph']}) @ {m['hz']}Hz{tag}")
                cf.CFRelease(arr)


def pick_mode(modes, target_hz=None, width=None, height=None, prefer_hidpi=True):
    candidates = [m for m in modes if m["usable"]]
    if width and height:
        filtered = [m for m in candidates if m["w"] == width and m["h"] == height]
        if filtered:
            candidates = filtered
    if target_hz is not None:
        # Match within 1.5 Hz tolerance (e.g. 59.94 vs 60.0)
        filtered = [m for m in candidates if abs(m["hz"] - target_hz) <= 1.5]
        if filtered:
            candidates = filtered
        else:
            # Otherwise pick highest Hz <= target_hz
            lower = [m for m in candidates if m["hz"] <= target_hz + 1.5]
            if lower:
                candidates = lower
    if not candidates:
        return None
    candidates.sort(
        key=lambda m: (
            1 if (prefer_hidpi and m["hidpi"]) else 0,
            1 if (m["w"] == 1920 and m["h"] == 1080) else 0,
            m["pw"] * m["ph"],
            m["hz"],
        ),
        reverse=True,
    )
    return candidates[0]


def configure(builtin_id, ext_id, make_ext_primary=False, target_hz=None, width=None, height=None, prefer_hidpi=True):
    modes_arr = None
    chosen = None
    if ext_id is not None and (target_hz is not None or (width and height)):
        modes_arr, modes = list_modes(ext_id)
        chosen = pick_mode(modes, target_hz=target_hz, width=width, height=height, prefer_hidpi=prefer_hidpi)
        if chosen:
            print(
                f"Selecting external mode: {chosen['w']}x{chosen['h']} "
                f"(px {chosen['pw']}x{chosen['ph']}) @ {chosen['hz']}Hz"
                f"{' HiDPI' if chosen['hidpi'] else ''}"
            )
        else:
            print("Warning: no matching external mode found; leaving mode unchanged.", file=sys.stderr)

    cfg = ctypes.c_void_p()
    err = cg.CGBeginDisplayConfiguration(ctypes.byref(cfg))
    if err != 0:
        if modes_arr:
            cf.CFRelease(modes_arr)
        raise RuntimeError(f"CGBeginDisplayConfiguration failed: {err}")

    try:
        if ext_id is not None and chosen is not None:
            err = cg.CGConfigureDisplayWithDisplayMode(cfg, ext_id, chosen["ptr"], None)
            if err != 0:
                raise RuntimeError(f"CGConfigureDisplayWithDisplayMode failed: {err}")

        if builtin_id is not None and ext_id is not None:
            b_rect = cg.CGDisplayBounds(builtin_id)
            ext_w = chosen["w"] if chosen else int(round(cg.CGDisplayBounds(ext_id).size.width))
            ext_h = chosen["h"] if chosen else int(round(cg.CGDisplayBounds(ext_id).size.height))
            b_w = int(round(b_rect.size.width))
            b_h = int(round(b_rect.size.height))

            if make_ext_primary:
                cg.CGConfigureDisplayOrigin(cfg, ext_id, 0, 0)
                cg.CGConfigureDisplayOrigin(cfg, builtin_id, -b_w, max(0, ext_h - b_h))
            else:
                cg.CGConfigureDisplayOrigin(cfg, builtin_id, 0, 0)
                cg.CGConfigureDisplayOrigin(cfg, ext_id, b_w, 0)

        err = cg.CGCompleteDisplayConfiguration(cfg, K_CG_CONFIGURE_PERMANENTLY)
        if err != 0:
            raise RuntimeError(f"CGCompleteDisplayConfiguration failed: {err}")
    except Exception:
        cg.CGCancelDisplayConfiguration(cfg)
        raise
    finally:
        if modes_arr:
            cf.CFRelease(modes_arr)

    if ext_id is not None:
        time.sleep(0.4)
        ensure_rgb_full(ext_id)


def ensure_rgb_full(ext_id):
    """If BetterDisplay is running, prefer 8-bit SDR RGB Full over YCbCr 4:2:2."""
    bd = "/Applications/BetterDisplay.app/Contents/MacOS/BetterDisplay"
    try:
        res = subprocess.run(
            [bd, "get", f"-displayID={ext_id}", "-connectionModeList"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=5,
        )
        if res.returncode != 0:
            return
        for line in res.stdout.splitlines():
            if "8bit SDR RGB Full" in line and " - " in line:
                mode_id = line.split(" - ", 1)[0].strip()
                if mode_id.isdigit():
                    subprocess.run(
                        [bd, "set", f"-displayID={ext_id}", f"-connectionMode={mode_id}"],
                        stdout=subprocess.DEVNULL,
                        stderr=subprocess.DEVNULL,
                        timeout=5,
                    )
                    print(f"Applied RGB Full color mode via BetterDisplay ({line.strip()}).", flush=True)
                    return
    except Exception:
        pass


def pull_workspaces_to_builtin():
    # Move focused/visible workspaces onto Built-in so nothing stays stranded on a blank display
    res = subprocess.run(
        ["/usr/local/bin/aerospace", "list-monitors", "--format", "%{monitor-id}\t%{monitor-name}"],
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
    )
    builtin_mon = None
    for line in res.stdout.splitlines():
        parts = line.split("\t", 1)
        if len(parts) == 2 and "Built-in" in parts[1]:
            builtin_mon = parts[0]
            break
    if not builtin_mon:
        return
    subprocess.run(["/usr/local/bin/aerospace", "focus-monitor", builtin_mon], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    ws_res = subprocess.run(
        ["/usr/local/bin/aerospace", "list-workspaces", "--monitor", "all", "--empty", "no"],
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
    )
    for ws in ws_res.stdout.splitlines():
        ws = ws.strip()
        if ws:
            subprocess.run(
                ["/usr/local/bin/aerospace", "summon-workspace", ws],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )


def main():
    parser = argparse.ArgumentParser(description="macOS display helper")
    sub = parser.add_subparsers(dest="cmd", required=True)

    sub.add_parser("status")

    p_safe = sub.add_parser("safe")
    p_safe.add_argument("--hz", type=float, default=60.0)
    p_safe.add_argument("--width", type=int, default=None)
    p_safe.add_argument("--height", type=int, default=None)
    p_safe.add_argument("--no-hidpi", action="store_true")

    p_ext = sub.add_parser("set-ext")
    p_ext.add_argument("--hz", type=float, default=60.0)
    p_ext.add_argument("--width", type=int, default=None)
    p_ext.add_argument("--height", type=int, default=None)
    p_ext.add_argument("--no-hidpi", action="store_true")
    p_ext.add_argument("--primary", action="store_true")

    p_wait = sub.add_parser("wait-and-fix")
    p_wait.add_argument("--hz", type=float, default=60.0)
    p_wait.add_argument("--width", type=int, default=None)
    p_wait.add_argument("--height", type=int, default=None)
    p_wait.add_argument("--no-hidpi", action="store_true")
    p_wait.add_argument("--timeout", type=int, default=180)

    p_clam = sub.add_parser("wait-clamshell")
    p_clam.add_argument("--hz", type=float, default=60.0)
    p_clam.add_argument("--width", type=int, default=2560)
    p_clam.add_argument("--height", type=int, default=1440)
    p_clam.add_argument("--no-hidpi", action="store_true")
    p_clam.add_argument("--timeout", type=int, default=120)

    args = parser.parse_args()

    if args.cmd == "status":
        print_status(show_modes=True)
        return

    if args.cmd == "safe":
        builtin_id, ext_ids = split_displays()
        ext_id = ext_ids[0] if ext_ids else None
        if builtin_id and ext_id:
            configure(
                builtin_id,
                ext_id,
                make_ext_primary=False,
                target_hz=args.hz,
                width=args.width,
                height=args.height,
                prefer_hidpi=not args.no_hidpi,
            )
            time.sleep(0.5)
            pull_workspaces_to_builtin()
        print_status(show_modes=True)
        return

    if args.cmd == "set-ext":
        builtin_id, ext_ids = split_displays()
        if not ext_ids:
            print("No external display detected.", file=sys.stderr)
            sys.exit(1)
        configure(
            builtin_id,
            ext_ids[0],
            make_ext_primary=args.primary,
            target_hz=args.hz,
            width=args.width,
            height=args.height,
            prefer_hidpi=not args.no_hidpi,
        )
        time.sleep(0.5)
        print_status(show_modes=False)
        return

    if args.cmd == "wait-and-fix":
        print(f"Waiting up to {args.timeout}s for external display to connect...", flush=True)
        deadline = time.time() + args.timeout
        while time.time() < deadline:
            builtin_id, ext_ids = split_displays()
            if ext_ids:
                print(f"External display detected (ID={ext_ids[0]})! Waiting 1.5s for macOS settle...", flush=True)
                time.sleep(1.5)
                builtin_id, ext_ids = split_displays()
                if not ext_ids:
                    continue
                configure(
                    builtin_id,
                    ext_ids[0],
                    make_ext_primary=False,
                    target_hz=args.hz,
                    width=args.width,
                    height=args.height,
                    prefer_hidpi=not args.no_hidpi,
                )
                time.sleep(0.8)
                pull_workspaces_to_builtin()
                print("Applied safe mode (Built-in Primary + external set to target Hz).", flush=True)
                print_status(show_modes=True)
                return
            time.sleep(0.5)
        print("Timed out waiting for external display.", file=sys.stderr)
        sys.exit(1)

    if args.cmd == "wait-clamshell":
        # Remember currently focused workspace so we bring it straight up on the external monitor
        prev_ws_res = subprocess.run(
            ["/usr/local/bin/aerospace", "list-workspaces", "--focused"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
        )
        prev_ws = prev_ws_res.stdout.strip() or "1"
        print(f"Waiting up to {args.timeout}s for lid close (clamshell mode); will keep workspace '{prev_ws}' focused...", flush=True)
        deadline = time.time() + args.timeout
        while time.time() < deadline:
            builtin_id, ext_ids = split_displays()
            if builtin_id is None and ext_ids:
                print(f"Clamshell detected (only external ID={ext_ids[0]})! Waiting 1.2s for settle...", flush=True)
                time.sleep(1.2)
                builtin_id, ext_ids = split_displays()
                if builtin_id is None and ext_ids:
                    configure(
                        None,
                        ext_ids[0],
                        make_ext_primary=True,
                        target_hz=args.hz,
                        width=args.width,
                        height=args.height,
                        prefer_hidpi=not args.no_hidpi,
                    )
                    time.sleep(0.5)
                    subprocess.run(
                        ["/usr/local/bin/aerospace", "workspace", "--", prev_ws],
                        stdout=subprocess.DEVNULL,
                        stderr=subprocess.DEVNULL,
                    )
                    print(f"Clamshell fixed permanently at {args.width}x{args.height} @ {args.hz}Hz HiDPI and switched to '{prev_ws}'!", flush=True)
                    print_status(show_modes=False)
                    return
            time.sleep(0.4)
        print("Timed out waiting for clamshell mode.", file=sys.stderr)
        sys.exit(1)


if __name__ == "__main__":
    main()
