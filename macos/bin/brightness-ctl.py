#!/usr/bin/python3
"""macOS display & keyboard backlight helper using built-in frameworks (zero third-party deps).

Display brightness commands (matching Sway $mode_brightness):
  brightness-ctl.py display-set <0-100>
  brightness-ctl.py display-up [delta]
  brightness-ctl.py display-down [delta]

Keyboard backlight commands:
  brightness-ctl.py keyboard-set <0-100>
  brightness-ctl.py keyboard-up [delta]
  brightness-ctl.py keyboard-down [delta]
  brightness-ctl.py keyboard-off
  brightness-ctl.py keyboard-on
  brightness-ctl.py keyboard-toggle
  brightness-ctl.py keyboard-auto-on
  brightness-ctl.py keyboard-auto-off
  brightness-ctl.py keyboard-auto-toggle

Inspection:
  brightness-ctl.py status [--json]
"""

from __future__ import annotations

import argparse
from collections.abc import Sequence
import ctypes
from dataclasses import dataclass
import json
import os
from pathlib import Path
import sys
import tempfile
from typing import Protocol

DEFAULT_DISPLAY_STEP = 5
DEFAULT_KEYBOARD_STEP = 10
DEFAULT_KEYBOARD_RESTORE = 0.5
ON_EPSILON = 1e-3
DEFAULT_KEYBOARD_ID = 1


def clamp_scalar(value: float) -> float:
    return max(0.0, min(1.0, float(value)))


def percent_to_scalar(percent: int) -> float:
    return clamp_scalar(percent / 100.0)


def scalar_to_percent(scalar: float) -> int:
    return int(round(clamp_scalar(scalar) * 100.0))


def step_scalar(current: float, delta_percent: int, direction: int) -> float:
    delta = abs(delta_percent) / 100.0
    return clamp_scalar(current + (delta if direction >= 0 else -delta))


@dataclass(frozen=True)
class BrightnessStatus:
    display_id: int | None
    display_percent: int | None
    keyboard_id: int | None
    keyboard_percent: int | None
    keyboard_auto: bool | None

    def to_dict(self) -> dict[str, int | bool | None]:
        return {
            "display_id": self.display_id,
            "display_brightness": self.display_percent,
            "keyboard_id": self.keyboard_id,
            "keyboard_brightness": self.keyboard_percent,
            "keyboard_auto_brightness": self.keyboard_auto,
        }


class BrightnessBackend(Protocol):
    def get_display_id(self) -> int | None: ...
    def get_display_brightness(self) -> float | None: ...
    def set_display_brightness(self, scalar: float) -> bool: ...
    def get_keyboard_id(self) -> int | None: ...
    def get_keyboard_brightness(self) -> float | None: ...
    def set_keyboard_brightness(self, scalar: float) -> bool: ...
    def get_keyboard_auto_brightness(self) -> bool | None: ...
    def set_keyboard_auto_brightness(self, enabled: bool) -> bool: ...


class StateStore(Protocol):
    def load_keyboard_brightness(self) -> float | None: ...
    def save_keyboard_brightness(self, scalar: float) -> None: ...


class JsonFileStateStore:
    """Stores the last non-zero keyboard backlight scalar across invocations."""

    def __init__(self, path: Path | None = None) -> None:
        if path is None:
            cache_root = Path(os.environ.get("XDG_CACHE_HOME", Path.home() / ".cache"))
            path = cache_root / "brightness-ctl-state.json"
        self._path = path

    def load_keyboard_brightness(self) -> float | None:
        try:
            raw = json.loads(self._path.read_text(encoding="utf-8"))
        except (OSError, ValueError, TypeError):
            return None
        val = raw.get("keyboard_brightness") if isinstance(raw, dict) else None
        if isinstance(val, (int, float)) and val >= ON_EPSILON:
            return clamp_scalar(float(val))
        return None

    def save_keyboard_brightness(self, scalar: float) -> None:
        clamped = clamp_scalar(scalar)
        if clamped < ON_EPSILON:
            return
        try:
            self._path.parent.mkdir(parents=True, exist_ok=True)
            fd, tmp_name = tempfile.mkstemp(
                prefix=".brightness-ctl-", suffix=".tmp", dir=str(self._path.parent)
            )
            try:
                with os.fdopen(fd, "w", encoding="utf-8") as fh:
                    json.dump({"keyboard_brightness": round(clamped, 4)}, fh)
                os.replace(tmp_name, self._path)
            except OSError:
                try:
                    os.unlink(tmp_name)
                except OSError:
                    pass
        except OSError:
            pass


class MacOSBrightnessBackend:
    """Lazy ctypes wrapper over DisplayServices and CoreBrightness private frameworks."""

    def __init__(self) -> None:
        self._cg: ctypes.CDLL | None = None
        self._ds: ctypes.CDLL | None = None
        self._objc: ctypes.CDLL | None = None
        self._cf: ctypes.CDLL | None = None
        self._cb_client: int | None = None
        self._cb_initialized = False
        self._display_id: int | None = None
        self._display_id_loaded = False
        self._keyboard_id: int | None = None
        self._keyboard_id_loaded = False

    def _load_display_libs(self) -> tuple[ctypes.CDLL, ctypes.CDLL]:
        if self._cg is None:
            cg = ctypes.CDLL("/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics")
            cg.CGGetOnlineDisplayList.argtypes = [
                ctypes.c_uint32,
                ctypes.POINTER(ctypes.c_uint32),
                ctypes.POINTER(ctypes.c_uint32),
            ]
            cg.CGGetOnlineDisplayList.restype = ctypes.c_int32
            cg.CGMainDisplayID.argtypes = []
            cg.CGMainDisplayID.restype = ctypes.c_uint32
            cg.CGDisplayIsBuiltin.argtypes = [ctypes.c_uint32]
            cg.CGDisplayIsBuiltin.restype = ctypes.c_bool
            self._cg = cg

        if self._ds is None:
            ds = ctypes.CDLL(
                "/System/Library/PrivateFrameworks/DisplayServices.framework/DisplayServices"
            )
            ds.DisplayServicesCanChangeBrightness.argtypes = [ctypes.c_uint32]
            ds.DisplayServicesCanChangeBrightness.restype = ctypes.c_bool
            ds.DisplayServicesGetBrightness.argtypes = [
                ctypes.c_uint32,
                ctypes.POINTER(ctypes.c_float),
            ]
            ds.DisplayServicesGetBrightness.restype = ctypes.c_int32
            ds.DisplayServicesSetBrightness.argtypes = [ctypes.c_uint32, ctypes.c_float]
            ds.DisplayServicesSetBrightness.restype = ctypes.c_int32
            self._ds = ds

        return self._cg, self._ds

    def _objc_msg(
        self,
        target: int,
        sel_name: bytes,
        *,
        restype: object = ctypes.c_void_p,
        argtypes: Sequence[object] = (),
        args: Sequence[object] = (),
    ):
        assert self._objc is not None
        fn_type = ctypes.CFUNCTYPE(restype, ctypes.c_void_p, ctypes.c_void_p, *argtypes)
        fn = fn_type(ctypes.cast(self._objc.objc_msgSend, ctypes.c_void_p).value)
        sel = self._objc.sel_registerName(sel_name)
        return fn(target, sel, *args)

    def _load_keyboard_client(self) -> int | None:
        if self._cb_initialized:
            return self._cb_client
        self._cb_initialized = True
        try:
            objc = ctypes.CDLL("/usr/lib/libobjc.A.dylib")
            objc.objc_getClass.argtypes = [ctypes.c_char_p]
            objc.objc_getClass.restype = ctypes.c_void_p
            objc.sel_registerName.argtypes = [ctypes.c_char_p]
            objc.sel_registerName.restype = ctypes.c_void_p

            cf = ctypes.CDLL("/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation")
            cf.CFArrayGetCount.argtypes = [ctypes.c_void_p]
            cf.CFArrayGetCount.restype = ctypes.c_long
            cf.CFArrayGetValueAtIndex.argtypes = [ctypes.c_void_p, ctypes.c_long]
            cf.CFArrayGetValueAtIndex.restype = ctypes.c_void_p
            cf.CFRelease.argtypes = [ctypes.c_void_p]
            cf.CFRelease.restype = None

            ctypes.CDLL(
                "/System/Library/PrivateFrameworks/CoreBrightness.framework/CoreBrightness"
            )
        except OSError:
            return None

        self._objc = objc
        self._cf = cf

        cls = objc.objc_getClass(b"KeyboardBrightnessClient")
        if not cls:
            return None
        alloc = self._objc_msg(cls, b"alloc")
        if not alloc:
            return None
        client = self._objc_msg(alloc, b"init")
        self._cb_client = int(client) if client else None
        return self._cb_client

    def get_display_id(self) -> int | None:
        if self._display_id_loaded:
            return self._display_id
        self._display_id_loaded = True
        try:
            cg, ds = self._load_display_libs()
        except OSError:
            return None

        displays = (ctypes.c_uint32 * 16)()
        count = ctypes.c_uint32(0)
        if cg.CGGetOnlineDisplayList(16, displays, ctypes.byref(count)) != 0 or count.value == 0:
            main_id = int(cg.CGMainDisplayID())
            self._display_id = main_id if ds.DisplayServicesCanChangeBrightness(main_id) else None
            return self._display_id

        online = [int(displays[i]) for i in range(count.value)]
        for did in online:
            if cg.CGDisplayIsBuiltin(did) and ds.DisplayServicesCanChangeBrightness(did):
                self._display_id = did
                return did
        for did in online:
            if ds.DisplayServicesCanChangeBrightness(did):
                self._display_id = did
                return did
        return None

    def get_display_brightness(self) -> float | None:
        did = self.get_display_id()
        if did is None:
            return None
        _, ds = self._load_display_libs()
        val = ctypes.c_float(0.0)
        if ds.DisplayServicesGetBrightness(did, ctypes.byref(val)) != 0:
            return None
        return clamp_scalar(val.value)

    def set_display_brightness(self, scalar: float) -> bool:
        did = self.get_display_id()
        if did is None:
            return False
        _, ds = self._load_display_libs()
        return ds.DisplayServicesSetBrightness(did, ctypes.c_float(clamp_scalar(scalar))) == 0

    def get_keyboard_id(self) -> int | None:
        if self._keyboard_id_loaded:
            return self._keyboard_id
        self._keyboard_id_loaded = True
        client = self._load_keyboard_client()
        if not client or self._cf is None:
            return None

        ids_ref = self._objc_msg(client, b"copyKeyboardBacklightIDs")
        if not ids_ref:
            self._keyboard_id = DEFAULT_KEYBOARD_ID
            return self._keyboard_id

        try:
            count = self._cf.CFArrayGetCount(ids_ref)
            if count <= 0:
                return None
            keyboard_ids: list[int] = []
            for idx in range(count):
                num_obj = self._cf.CFArrayGetValueAtIndex(ids_ref, idx)
                kid = int(
                    self._objc_msg(num_obj, b"unsignedLongLongValue", restype=ctypes.c_uint64)
                )
                keyboard_ids.append(kid)
            for kid in keyboard_ids:
                if self._objc_msg(
                    client,
                    b"isKeyboardBuiltIn:",
                    restype=ctypes.c_bool,
                    argtypes=(ctypes.c_uint64,),
                    args=(kid,),
                ):
                    self._keyboard_id = kid
                    return kid
            self._keyboard_id = keyboard_ids[0]
            return self._keyboard_id
        finally:
            self._cf.CFRelease(ids_ref)

    def get_keyboard_brightness(self) -> float | None:
        client = self._load_keyboard_client()
        kid = self.get_keyboard_id()
        if not client or kid is None:
            return None
        val = self._objc_msg(
            client,
            b"brightnessForKeyboard:",
            restype=ctypes.c_float,
            argtypes=(ctypes.c_uint64,),
            args=(kid,),
        )
        if val < 0.0:
            return None
        return clamp_scalar(float(val))

    def set_keyboard_brightness(self, scalar: float) -> bool:
        client = self._load_keyboard_client()
        kid = self.get_keyboard_id()
        if not client or kid is None:
            return False
        return bool(
            self._objc_msg(
                client,
                b"setBrightness:forKeyboard:",
                restype=ctypes.c_bool,
                argtypes=(ctypes.c_float, ctypes.c_uint64),
                args=(clamp_scalar(scalar), kid),
            )
        )

    def get_keyboard_auto_brightness(self) -> bool | None:
        client = self._load_keyboard_client()
        kid = self.get_keyboard_id()
        if not client or kid is None:
            return None
        return bool(
            self._objc_msg(
                client,
                b"isAutoBrightnessEnabledForKeyboard:",
                restype=ctypes.c_bool,
                argtypes=(ctypes.c_uint64,),
                args=(kid,),
            )
        )

    def set_keyboard_auto_brightness(self, enabled: bool) -> bool:
        client = self._load_keyboard_client()
        kid = self.get_keyboard_id()
        if not client or kid is None:
            return False
        return bool(
            self._objc_msg(
                client,
                b"enableAutoBrightness:forKeyboard:",
                restype=ctypes.c_bool,
                argtypes=(ctypes.c_bool, ctypes.c_uint64),
                args=(bool(enabled), kid),
            )
        )


def _set_display(backend: BrightnessBackend, target_scalar: float) -> tuple[int, str]:
    target = clamp_scalar(target_scalar)
    if not backend.set_display_brightness(target):
        return 1, "Error: display brightness is not adjustable."
    actual = backend.get_display_brightness()
    pct = scalar_to_percent(actual if actual is not None else target)
    return 0, f"Display brightness set to {pct}%"


def _step_display(backend: BrightnessBackend, delta: int, direction: int) -> tuple[int, str]:
    cur = backend.get_display_brightness()
    if cur is None:
        return 1, "Error: unable to read current display brightness."
    target = step_scalar(cur, delta, direction)
    if not backend.set_display_brightness(target):
        return 1, "Error: display brightness is not adjustable."
    actual = backend.get_display_brightness()
    pct = scalar_to_percent(actual if actual is not None else target)
    verb = "increased" if direction >= 0 else "decreased"
    return 0, f"Display brightness {verb} to {pct}%"


def _apply_keyboard_manual(
    backend: BrightnessBackend,
    store: StateStore,
    target_scalar: float,
    current_scalar: float | None,
) -> tuple[int, int | str]:
    target = clamp_scalar(target_scalar)
    if target < ON_EPSILON and current_scalar is not None and current_scalar >= ON_EPSILON:
        store.save_keyboard_brightness(current_scalar)
    if not backend.set_keyboard_auto_brightness(False):
        return 1, "Error: unable to disable keyboard auto-brightness."
    if not backend.set_keyboard_brightness(target):
        return 1, "Error: keyboard backlight is not adjustable."
    if target >= ON_EPSILON:
        store.save_keyboard_brightness(target)
    actual = backend.get_keyboard_brightness()
    return 0, scalar_to_percent(actual if actual is not None else target)


def _set_keyboard_manual(
    backend: BrightnessBackend,
    store: StateStore,
    target_scalar: float,
) -> tuple[int, str]:
    code, result = _apply_keyboard_manual(
        backend, store, target_scalar, backend.get_keyboard_brightness()
    )
    if code != 0:
        return code, str(result)
    return 0, f"Keyboard backlight set to {result}% (auto-brightness off)"


def _step_keyboard(
    backend: BrightnessBackend,
    store: StateStore,
    delta: int,
    direction: int,
) -> tuple[int, str]:
    cur = backend.get_keyboard_brightness()
    if cur is None:
        return 1, "Error: unable to read current keyboard backlight."
    target = step_scalar(cur, delta, direction)
    code, result = _apply_keyboard_manual(backend, store, target, cur)
    if code != 0:
        return code, str(result)
    verb = "increased" if direction >= 0 else "decreased"
    return 0, f"Keyboard backlight {verb} to {result}% (auto-brightness off)"


def _keyboard_off(backend: BrightnessBackend, store: StateStore) -> tuple[int, str]:
    cur = backend.get_keyboard_brightness()
    if cur is not None and cur >= ON_EPSILON:
        store.save_keyboard_brightness(cur)
    if not backend.set_keyboard_auto_brightness(False):
        return 1, "Error: unable to disable keyboard auto-brightness."
    if not backend.set_keyboard_brightness(0.0):
        return 1, "Error: unable to turn off keyboard backlight."
    return 0, "Keyboard backlight off (auto-brightness off)"


def _keyboard_on(backend: BrightnessBackend, store: StateStore) -> tuple[int, str]:
    cur = backend.get_keyboard_brightness()
    if cur is None:
        return 1, "Error: unable to read current keyboard backlight."
    if cur >= ON_EPSILON:
        return 0, f"Keyboard backlight already on ({scalar_to_percent(cur)}%)"
    target = store.load_keyboard_brightness() or DEFAULT_KEYBOARD_RESTORE
    if not backend.set_keyboard_brightness(target):
        return 1, "Error: unable to turn on keyboard backlight."
    actual = backend.get_keyboard_brightness()
    pct = scalar_to_percent(actual if actual is not None else target)
    return 0, f"Keyboard backlight on ({pct}%)"


def _keyboard_toggle(backend: BrightnessBackend, store: StateStore) -> tuple[int, str]:
    cur = backend.get_keyboard_brightness()
    if cur is None:
        return 1, "Error: unable to read current keyboard backlight."
    if cur >= ON_EPSILON:
        return _keyboard_off(backend, store)
    return _keyboard_on(backend, store)


def _set_keyboard_auto(backend: BrightnessBackend, enabled: bool) -> tuple[int, str]:
    if not backend.set_keyboard_auto_brightness(enabled):
        return 1, "Error: unable to change keyboard auto-brightness."
    state = "on" if enabled else "off"
    return 0, f"Keyboard auto-brightness {state}"


def _toggle_keyboard_auto(backend: BrightnessBackend) -> tuple[int, str]:
    cur = backend.get_keyboard_auto_brightness()
    if cur is None:
        return 1, "Error: unable to read keyboard auto-brightness state."
    return _set_keyboard_auto(backend, not cur)


def collect_status(backend: BrightnessBackend) -> BrightnessStatus:
    display_scalar = backend.get_display_brightness()
    keyboard_scalar = backend.get_keyboard_brightness()
    return BrightnessStatus(
        display_id=backend.get_display_id(),
        display_percent=(
            scalar_to_percent(display_scalar) if display_scalar is not None else None
        ),
        keyboard_id=backend.get_keyboard_id(),
        keyboard_percent=(
            scalar_to_percent(keyboard_scalar) if keyboard_scalar is not None else None
        ),
        keyboard_auto=backend.get_keyboard_auto_brightness(),
    )


def format_status_json(status: BrightnessStatus) -> str:
    return json.dumps(status.to_dict())


def format_status_text(status: BrightnessStatus) -> str:
    disp = (
        f"{status.display_percent}%"
        if status.display_percent is not None
        else "unavailable"
    )
    kbd = (
        f"{status.keyboard_percent}%"
        if status.keyboard_percent is not None
        else "unavailable"
    )
    auto = (
        "on"
        if status.keyboard_auto is True
        else ("off" if status.keyboard_auto is False else "unavailable")
    )
    return f"Display: {disp} | Keyboard: {kbd} (auto: {auto})"


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="macOS display and keyboard backlight control helper"
    )
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_dset = sub.add_parser("display-set")
    p_dset.add_argument("percent", type=int)

    p_dup = sub.add_parser("display-up")
    p_dup.add_argument("delta", type=int, nargs="?", default=DEFAULT_DISPLAY_STEP)

    p_ddown = sub.add_parser("display-down")
    p_ddown.add_argument("delta", type=int, nargs="?", default=DEFAULT_DISPLAY_STEP)

    p_kset = sub.add_parser("keyboard-set")
    p_kset.add_argument("percent", type=int)

    p_kup = sub.add_parser("keyboard-up")
    p_kup.add_argument("delta", type=int, nargs="?", default=DEFAULT_KEYBOARD_STEP)

    p_kdown = sub.add_parser("keyboard-down")
    p_kdown.add_argument("delta", type=int, nargs="?", default=DEFAULT_KEYBOARD_STEP)

    sub.add_parser("keyboard-off")
    sub.add_parser("keyboard-on")
    sub.add_parser("keyboard-toggle")
    sub.add_parser("keyboard-auto-on")
    sub.add_parser("keyboard-auto-off")
    sub.add_parser("keyboard-auto-toggle")

    p_status = sub.add_parser("status")
    p_status.add_argument("--json", action="store_true")

    return parser


def run_cli(
    argv: Sequence[str],
    backend: BrightnessBackend,
    store: StateStore,
) -> tuple[int, str]:
    args = build_parser().parse_args(list(argv))

    if args.cmd == "display-set":
        return _set_display(backend, percent_to_scalar(args.percent))
    if args.cmd == "display-up":
        return _step_display(backend, args.delta, +1)
    if args.cmd == "display-down":
        return _step_display(backend, args.delta, -1)
    if args.cmd == "keyboard-set":
        return _set_keyboard_manual(backend, store, percent_to_scalar(args.percent))
    if args.cmd == "keyboard-up":
        return _step_keyboard(backend, store, args.delta, +1)
    if args.cmd == "keyboard-down":
        return _step_keyboard(backend, store, args.delta, -1)
    if args.cmd == "keyboard-off":
        return _keyboard_off(backend, store)
    if args.cmd == "keyboard-on":
        return _keyboard_on(backend, store)
    if args.cmd == "keyboard-toggle":
        return _keyboard_toggle(backend, store)
    if args.cmd == "keyboard-auto-on":
        return _set_keyboard_auto(backend, True)
    if args.cmd == "keyboard-auto-off":
        return _set_keyboard_auto(backend, False)
    if args.cmd == "keyboard-auto-toggle":
        return _toggle_keyboard_auto(backend)
    if args.cmd == "status":
        status = collect_status(backend)
        return 0, format_status_json(status) if args.json else format_status_text(status)
    return 1, f"Error: unknown command {args.cmd}"


def main(argv: Sequence[str] | None = None) -> int:
    code, message = run_cli(
        sys.argv[1:] if argv is None else argv,
        MacOSBrightnessBackend(),
        JsonFileStateStore(),
    )
    stream = sys.stdout if code == 0 else sys.stderr
    print(message, file=stream)
    return code


if __name__ == "__main__":
    raise SystemExit(main())
