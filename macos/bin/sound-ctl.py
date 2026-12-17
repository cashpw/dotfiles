#!/usr/bin/python3
"""macOS sound & media control helper using built-in frameworks (zero third-party deps).

Volume commands (matching scripts/sound/volume.sh):
  sound-ctl.py volume-set <0-100>
  sound-ctl.py volume-up [delta]
  sound-ctl.py volume-down [delta]
  sound-ctl.py mute
  sound-ctl.py unmute
  sound-ctl.py mute-toggle

Media commands (matching Sway $mode_sound playerctl bindings):
  sound-ctl.py play-pause
  sound-ctl.py next
  sound-ctl.py previous
  sound-ctl.py stop
  sound-ctl.py position <signed-seconds>   (e.g. -15 or +15)
  sound-ctl.py shuffle-toggle

Inspection:
  sound-ctl.py status [--json]
"""

from __future__ import annotations

import argparse
import ctypes
import ctypes.util
import json
import re
import subprocess
import sys

ca = ctypes.CDLL(ctypes.util.find_library("CoreAudio"))
at = ctypes.CDLL(ctypes.util.find_library("AudioToolbox"))
cf = ctypes.CDLL(ctypes.util.find_library("CoreFoundation"))


def _fourcc(code: str) -> int:
    b = code.encode("ascii")
    return (b[0] << 24) | (b[1] << 16) | (b[2] << 8) | b[3]


class AudioObjectPropertyAddress(ctypes.Structure):
    _fields_ = [
        ("mSelector", ctypes.c_uint32),
        ("mScope", ctypes.c_uint32),
        ("mElement", ctypes.c_uint32),
    ]


K_AUDIO_OBJECT_SYSTEM_OBJECT = 1
K_AUDIO_HARDWARE_PROPERTY_DEFAULT_OUTPUT_DEVICE = _fourcc("dOut")
K_AUDIO_OBJECT_PROPERTY_NAME = _fourcc("lnam")
K_AUDIO_OBJECT_PROPERTY_SCOPE_GLOBAL = _fourcc("glob")
K_AUDIO_OBJECT_PROPERTY_SCOPE_OUTPUT = _fourcc("outp")
K_AUDIO_OBJECT_PROPERTY_ELEMENT_MAIN = 0
K_AUDIO_DEVICE_PROPERTY_MUTE = _fourcc("mute")
K_AUDIO_HARDWARE_SERVICE_PROPERTY_VIRTUAL_MAIN_VOLUME = _fourcc("vmvc")
K_CF_STRING_ENCODING_UTF8 = 0x08000100

ca.AudioObjectGetPropertyData.argtypes = [
    ctypes.c_uint32,
    ctypes.POINTER(AudioObjectPropertyAddress),
    ctypes.c_uint32,
    ctypes.c_void_p,
    ctypes.POINTER(ctypes.c_uint32),
    ctypes.c_void_p,
]
ca.AudioObjectGetPropertyData.restype = ctypes.c_int32

ca.AudioObjectIsPropertySettable.argtypes = [
    ctypes.c_uint32,
    ctypes.POINTER(AudioObjectPropertyAddress),
    ctypes.POINTER(ctypes.c_bool),
]
ca.AudioObjectIsPropertySettable.restype = ctypes.c_int32

ca.AudioObjectSetPropertyData.argtypes = [
    ctypes.c_uint32,
    ctypes.POINTER(AudioObjectPropertyAddress),
    ctypes.c_uint32,
    ctypes.c_void_p,
    ctypes.c_uint32,
    ctypes.c_void_p,
]
ca.AudioObjectSetPropertyData.restype = ctypes.c_int32

at.AudioHardwareServiceGetPropertyData.argtypes = ca.AudioObjectGetPropertyData.argtypes
at.AudioHardwareServiceGetPropertyData.restype = ctypes.c_int32
at.AudioHardwareServiceIsPropertySettable.argtypes = ca.AudioObjectIsPropertySettable.argtypes
at.AudioHardwareServiceIsPropertySettable.restype = ctypes.c_int32
at.AudioHardwareServiceSetPropertyData.argtypes = ca.AudioObjectSetPropertyData.argtypes
at.AudioHardwareServiceSetPropertyData.restype = ctypes.c_int32

cf.CFStringGetCString.argtypes = [ctypes.c_void_p, ctypes.c_char_p, ctypes.c_long, ctypes.c_uint32]
cf.CFStringGetCString.restype = ctypes.c_bool
cf.CFRelease.argtypes = [ctypes.c_void_p]
cf.CFRelease.restype = None

SPOTIFY_BUNDLE_ID = "com.spotify.client"
MUSIC_BUNDLE_ID = "com.apple.Music"

# HID media key codes from <IOKit/hidsystem/ev_keymap.h>
NX_KEYTYPE_PLAY = 16
NX_KEYTYPE_NEXT = 17
NX_KEYTYPE_PREVIOUS = 18
NX_KEYTYPE_FAST = 19
NX_KEYTYPE_REWIND = 20


def _refresh_swiftbar(plugin: str = "sound") -> None:
    try:
        subprocess.Popen(
            ["/usr/bin/open", "-g", f"swiftbar://refreshplugin?name={plugin}"],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
        )
    except OSError:
        pass


def _default_output_device() -> int | None:
    dev_id = ctypes.c_uint32(0)
    size = ctypes.c_uint32(ctypes.sizeof(dev_id))
    addr = AudioObjectPropertyAddress(
        K_AUDIO_HARDWARE_PROPERTY_DEFAULT_OUTPUT_DEVICE,
        K_AUDIO_OBJECT_PROPERTY_SCOPE_GLOBAL,
        K_AUDIO_OBJECT_PROPERTY_ELEMENT_MAIN,
    )
    err = ca.AudioObjectGetPropertyData(
        K_AUDIO_OBJECT_SYSTEM_OBJECT,
        ctypes.byref(addr),
        0,
        None,
        ctypes.byref(size),
        ctypes.byref(dev_id),
    )
    if err != 0 or dev_id.value == 0:
        return None
    return dev_id.value


def _device_name(dev_id: int) -> str | None:
    name_ref = ctypes.c_void_p()
    size = ctypes.c_uint32(ctypes.sizeof(name_ref))
    addr = AudioObjectPropertyAddress(
        K_AUDIO_OBJECT_PROPERTY_NAME,
        K_AUDIO_OBJECT_PROPERTY_SCOPE_GLOBAL,
        K_AUDIO_OBJECT_PROPERTY_ELEMENT_MAIN,
    )
    err = ca.AudioObjectGetPropertyData(
        dev_id, ctypes.byref(addr), 0, None, ctypes.byref(size), ctypes.byref(name_ref)
    )
    if err != 0 or not name_ref.value:
        return None
    try:
        buf = ctypes.create_string_buffer(512)
        if cf.CFStringGetCString(name_ref.value, buf, len(buf), K_CF_STRING_ENCODING_UTF8):
            return buf.value.decode("utf-8", errors="replace")
        return None
    finally:
        cf.CFRelease(name_ref.value)


def _osascript_volume_settings() -> tuple[int | None, bool | None]:
    res = subprocess.run(
        ["/usr/bin/osascript", "-e", "get volume settings"],
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
        timeout=2.0,
        check=False,
    )
    if res.returncode != 0:
        return None, None
    out = res.stdout.strip()
    vol = None
    muted = None
    m_vol = re.search(r"output volume:(\d+)", out)
    if m_vol:
        vol = int(m_vol.group(1))
    m_mute = re.search(r"output muted:(true|false)", out)
    if m_mute:
        muted = m_mute.group(1) == "true"
    return vol, muted


def get_volume_scalar() -> float | None:
    dev_id = _default_output_device()
    if dev_id is not None:
        vol = ctypes.c_float(0.0)
        size = ctypes.c_uint32(ctypes.sizeof(vol))
        addr = AudioObjectPropertyAddress(
            K_AUDIO_HARDWARE_SERVICE_PROPERTY_VIRTUAL_MAIN_VOLUME,
            K_AUDIO_OBJECT_PROPERTY_SCOPE_OUTPUT,
            K_AUDIO_OBJECT_PROPERTY_ELEMENT_MAIN,
        )
        if (
            at.AudioHardwareServiceGetPropertyData(
                dev_id, ctypes.byref(addr), 0, None, ctypes.byref(size), ctypes.byref(vol)
            )
            == 0
        ):
            return max(0.0, min(1.0, float(vol.value)))
    vol_pct, _ = _osascript_volume_settings()
    return (vol_pct / 100.0) if vol_pct is not None else None


def set_volume_scalar(scalar: float) -> bool:
    clamped = max(0.0, min(1.0, float(scalar)))
    dev_id = _default_output_device()
    if dev_id is not None:
        addr = AudioObjectPropertyAddress(
            K_AUDIO_HARDWARE_SERVICE_PROPERTY_VIRTUAL_MAIN_VOLUME,
            K_AUDIO_OBJECT_PROPERTY_SCOPE_OUTPUT,
            K_AUDIO_OBJECT_PROPERTY_ELEMENT_MAIN,
        )
        settable = ctypes.c_bool(False)
        if (
            at.AudioHardwareServiceIsPropertySettable(dev_id, ctypes.byref(addr), ctypes.byref(settable))
            == 0
            and settable.value
        ):
            val = ctypes.c_float(clamped)
            if (
                at.AudioHardwareServiceSetPropertyData(
                    dev_id, ctypes.byref(addr), 0, None, ctypes.sizeof(val), ctypes.byref(val)
                )
                == 0
            ):
                return True

    # Fallback to Standard Additions AppleScript when CoreAudio VirtualMainVolume is unavailable
    vol_pct, _ = _osascript_volume_settings()
    if vol_pct is None:
        return False
    target_pct = max(0, min(100, int(round(clamped * 100))))
    res = subprocess.run(
        ["/usr/bin/osascript", "-e", f"set volume output volume {target_pct}"],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        timeout=2.0,
        check=False,
    )
    return res.returncode == 0


def get_muted() -> bool | None:
    dev_id = _default_output_device()
    if dev_id is not None:
        muted = ctypes.c_uint32(0)
        size = ctypes.c_uint32(ctypes.sizeof(muted))
        addr = AudioObjectPropertyAddress(
            K_AUDIO_DEVICE_PROPERTY_MUTE,
            K_AUDIO_OBJECT_PROPERTY_SCOPE_OUTPUT,
            K_AUDIO_OBJECT_PROPERTY_ELEMENT_MAIN,
        )
        if (
            at.AudioHardwareServiceGetPropertyData(
                dev_id, ctypes.byref(addr), 0, None, ctypes.byref(size), ctypes.byref(muted)
            )
            == 0
        ):
            return bool(muted.value)
        if (
            ca.AudioObjectGetPropertyData(
                dev_id, ctypes.byref(addr), 0, None, ctypes.byref(size), ctypes.byref(muted)
            )
            == 0
        ):
            return bool(muted.value)
    _, os_muted = _osascript_volume_settings()
    return os_muted


def set_muted(muted: bool) -> bool:
    dev_id = _default_output_device()
    if dev_id is not None:
        addr = AudioObjectPropertyAddress(
            K_AUDIO_DEVICE_PROPERTY_MUTE,
            K_AUDIO_OBJECT_PROPERTY_SCOPE_OUTPUT,
            K_AUDIO_OBJECT_PROPERTY_ELEMENT_MAIN,
        )
        val = ctypes.c_uint32(1 if muted else 0)
        for is_settable, set_prop in (
            (at.AudioHardwareServiceIsPropertySettable, at.AudioHardwareServiceSetPropertyData),
            (ca.AudioObjectIsPropertySettable, ca.AudioObjectSetPropertyData),
        ):
            settable = ctypes.c_bool(False)
            if is_settable(dev_id, ctypes.byref(addr), ctypes.byref(settable)) == 0 and settable.value:
                if set_prop(dev_id, ctypes.byref(addr), 0, None, ctypes.sizeof(val), ctypes.byref(val)) == 0:
                    return True

    flag = "with output muted" if muted else "without output muted"
    res = subprocess.run(
        ["/usr/bin/osascript", "-e", f"set volume {flag}"],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        timeout=2.0,
        check=False,
    )
    return res.returncode == 0


def _running_pid(bundle_id: str) -> int | None:
    res = subprocess.run(
        ["/usr/bin/lsappinfo", "info", "-only", "pid", bundle_id],
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
        timeout=2.0,
        check=False,
    )
    if res.returncode != 0:
        return None
    m = re.search(r'"pid"\s*=\s*(\d+)', res.stdout)
    return int(m.group(1)) if m else None


def _run_applescript(script: str) -> tuple[int, str]:
    res = subprocess.run(
        ["/usr/bin/osascript", "-e", script],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=3.0,
        check=False,
    )
    return res.returncode, res.stdout.strip()


_PLAYER_SPECS = {
    "Spotify": {
        "bundle_id": SPOTIFY_BUNDLE_ID,
        "shuffle_prop": "shuffling",
        "shuffle_stmt": "if shuffling enabled then set shuffling to not shuffling",
        "stop_cmd": "pause",
        "dur_divisor": 1000.0,
    },
    "Music": {
        "bundle_id": MUSIC_BUNDLE_ID,
        "shuffle_prop": "shuffle enabled",
        "shuffle_stmt": "set shuffle enabled to not shuffle enabled",
        "stop_cmd": "stop",
        "dur_divisor": 1.0,
    },
}


def _query_apple_player(app_name: str) -> dict | None:
    spec = _PLAYER_SPECS[app_name]
    if _running_pid(spec["bundle_id"]) is None:
        return None
    script = f"""
    tell application "{app_name}"
        set pState to player state as string
        set pShuffle to {spec["shuffle_prop"]}
        set pPos to 0
        set tName to ""
        set tArtist to ""
        set tDur to 0
        try
            set pPos to player position
            set tName to name of current track
            set tArtist to artist of current track
            set tDur to (duration of current track) / {spec["dur_divisor"]}
        end try
        return pState & linefeed & (pShuffle as string) & linefeed & (pPos as string) & linefeed & (tDur as string) & linefeed & tName & linefeed & tArtist
    end tell
    """
    rc, out = _run_applescript(script)
    if rc != 0 or not out:
        return None
    lines = out.splitlines()
    if len(lines) < 4:
        return None
    return {
        "player": app_name,
        "state": lines[0].strip(),
        "shuffle": lines[1].strip().lower() == "true",
        "position": _safe_float(lines[2]),
        "duration": _safe_float(lines[3]),
        "track": lines[4].strip() if len(lines) > 4 else "",
        "artist": lines[5].strip() if len(lines) > 5 else "",
    }


def _safe_float(s: str) -> float:
    try:
        return float(s.strip())
    except ValueError:
        return 0.0


def _audio_out_pids() -> set[int]:
    """Return PIDs currently holding a coreaudiod audio-out power assertion."""
    res = subprocess.run(
        ["/usr/bin/pmset", "-g", "assertions"],
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
        timeout=2.0,
        check=False,
    )
    if res.returncode != 0:
        return set()
    pids: set[int] = set()
    lines = res.stdout.splitlines()
    for i, line in enumerate(lines):
        if "coreaudiod" not in line:
            continue
        block = "\n".join(lines[i : i + 4])
        if "Resources: audio-out" in block:
            m = re.search(r"Created for PID:\s*(\d+)", block)
            if m:
                pids.add(int(m.group(1)))
    return pids


def _post_media_key(key_code: int) -> bool:
    jxa = f"""
    ObjC.import("Cocoa");
    ObjC.import("Quartz");
    const keyCode = {key_code};
    for (const flags of [0x0a00, 0x0b00]) {{
        const ev = $.NSEvent.otherEventWithTypeLocationModifierFlagsTimestampWindowNumberContextSubtypeData1Data2(
            $.NSEventTypeSystemDefined,
            $.NSZeroPoint,
            flags,
            0,
            0,
            null,
            8,
            (keyCode << 16) | flags,
            -1
        );
        $.CGEventPost($.kCGHIDEventTap, ev.CGEvent);
    }}
    """
    res = subprocess.run(
        ["/usr/bin/osascript", "-l", "JavaScript", "-e", jxa],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        timeout=3.0,
        check=False,
    )
    return res.returncode == 0


def _control_apple_player(app_name: str, action: str, delta: float = 0.0) -> bool:
    spec = _PLAYER_SPECS[app_name]
    simple_cmds = {
        "play-pause": "playpause",
        "next": "next track",
        "previous": "previous track",
        "stop": spec["stop_cmd"],
        "shuffle-toggle": spec["shuffle_stmt"],
    }
    if action in simple_cmds:
        rc, _ = _run_applescript(f'tell application "{app_name}" to {simple_cmds[action]}')
        return rc == 0
    if action == "position":
        script = f"""
        tell application "{app_name}"
            try
                set curPos to player position
                set durSec to (duration of current track) / {spec["dur_divisor"]}
                set nextPos to curPos + ({delta})
                if nextPos < 0 then set nextPos to 0
                if durSec > 0 and nextPos > durSec then set nextPos to durSec
                set player position to nextPos
            end try
        end tell
        """
        rc, _ = _run_applescript(script)
        return rc == 0
    return False


def _control_hid(action: str, delta: float, audio_active: bool) -> bool:
    key_map = {
        "play-pause": NX_KEYTYPE_PLAY,
        "next": NX_KEYTYPE_NEXT,
        "previous": NX_KEYTYPE_PREVIOUS,
    }
    if action in key_map:
        return _post_media_key(key_map[action])
    if action == "stop":
        # Avoid toggling playback ON when nothing is playing
        return _post_media_key(NX_KEYTYPE_PLAY) if audio_active else True
    if action == "position":
        return _post_media_key(NX_KEYTYPE_FAST if delta >= 0 else NX_KEYTYPE_REWIND)
    if action == "shuffle-toggle":
        print("Shuffle toggle requires Spotify or Music to be running.", file=sys.stderr)
        return False
    return False


def _select_apple_players() -> tuple[dict | None, dict | None]:
    return _query_apple_player("Spotify"), _query_apple_player("Music")


def handle_media(action: str, delta: float = 0.0) -> int:
    sp, mu = _select_apple_players()
    for info in (sp, mu):
        if info and info["state"] == "playing":
            ok = _control_apple_player(info["player"], action, delta)
            _refresh_swiftbar("sound")
            return 0 if ok else 1

    # Check if another app (e.g. Chrome YouTube) is actively playing audio
    sp_pid = _running_pid(SPOTIFY_BUNDLE_ID)
    mu_pid = _running_pid(MUSIC_BUNDLE_ID)
    known_pids = {p for p in (sp_pid, mu_pid) if p is not None}
    other_audio = bool(_audio_out_pids() - known_pids)

    if other_audio:
        ok = _control_hid(action, delta, audio_active=True)
        _refresh_swiftbar("sound")
        return 0 if ok else 1

    # Prefer a running (paused/stopped) Spotify or Music over HID so pressing Play
    # never accidentally launches Apple Music when Spotify is open.
    for info in (sp, mu):
        if info:
            ok = _control_apple_player(info["player"], action, delta)
            _refresh_swiftbar("sound")
            return 0 if ok else 1

    ok = _control_hid(action, delta, audio_active=False)
    _refresh_swiftbar("sound")
    return 0 if ok else 1


def handle_status(as_json: bool) -> int:
    dev_id = _default_output_device()
    device_name = _device_name(dev_id) if dev_id is not None else None
    scalar = get_volume_scalar()
    volume_pct = int(round(scalar * 100)) if scalar is not None else None
    muted = get_muted()

    sp, mu = _select_apple_players()
    player_info = (
        next((p for p in (sp, mu) if p and p["state"] == "playing"), None)
        or sp
        or mu
    )

    payload = {
        "device": device_name,
        "volume": volume_pct,
        "muted": muted,
        "player": player_info,
    }

    if as_json:
        print(json.dumps(payload))
        return 0

    vol_str = f"{volume_pct}%" if volume_pct is not None else "unavailable"
    mute_str = " (muted)" if muted else ""
    dev_str = device_name or "unknown device"
    print(f"Output: {dev_str} | Volume: {vol_str}{mute_str}")
    if player_info:
        track = player_info.get("track") or ""
        artist = player_info.get("artist") or ""
        now = f"{track} - {artist}" if artist and track else (track or "no track")
        print(
            f"Player: {player_info['player']} [{player_info['state']}] "
            f"shuffle={'on' if player_info['shuffle'] else 'off'} | {now}"
        )
    return 0


def _parse_signed_seconds(raw: str) -> float:
    s = raw.strip()
    if s.endswith("-") and len(s) > 1:
        return -float(s[:-1])
    if s.endswith("+") and len(s) > 1:
        return float(s[:-1])
    return float(s)


def main() -> int:
    # Allow `sound-ctl.py position -15` without requiring explicit `--`
    argv = list(sys.argv[1:])
    if len(argv) >= 2 and argv[0] == "position" and re.match(r"^-\d", argv[1]):
        argv = ["position", "--", *argv[1:]]

    parser = argparse.ArgumentParser(description="macOS sound and media control helper")
    sub = parser.add_subparsers(dest="cmd", required=True)

    p_set = sub.add_parser("volume-set")
    p_set.add_argument("percent", type=int)

    p_up = sub.add_parser("volume-up")
    p_up.add_argument("delta", type=int, nargs="?", default=2)

    p_down = sub.add_parser("volume-down")
    p_down.add_argument("delta", type=int, nargs="?", default=2)

    sub.add_parser("mute")
    sub.add_parser("unmute")
    sub.add_parser("mute-toggle")

    sub.add_parser("play-pause")
    sub.add_parser("next")
    sub.add_parser("previous")
    sub.add_parser("stop")
    sub.add_parser("shuffle-toggle")

    p_pos = sub.add_parser("position")
    p_pos.add_argument("delta", type=_parse_signed_seconds)

    p_status = sub.add_parser("status")
    p_status.add_argument("--json", action="store_true")

    args = parser.parse_args(argv)

    if args.cmd == "volume-set":
        target = max(0, min(100, args.percent))
        if not set_volume_scalar(target / 100.0):
            print("Error: output volume is not adjustable on the current device.", file=sys.stderr)
            return 1
        _refresh_swiftbar("sound")
        print(f"Volume set to {target}%")
        return 0

    if args.cmd in ("volume-up", "volume-down"):
        cur = get_volume_scalar()
        if cur is None:
            print("Error: unable to read current volume.", file=sys.stderr)
            return 1
        delta = abs(args.delta) / 100.0
        target = cur + delta if args.cmd == "volume-up" else cur - delta
        if not set_volume_scalar(target):
            print("Error: output volume is not adjustable on the current device.", file=sys.stderr)
            return 1
        actual = get_volume_scalar()
        pct = int(round((actual if actual is not None else max(0.0, min(1.0, target))) * 100))
        _refresh_swiftbar("sound")
        direction = "increased" if args.cmd == "volume-up" else "decreased"
        print(f"Volume {direction} to {pct}%")
        return 0

    if args.cmd == "mute":
        if not set_muted(True):
            print("Error: unable to mute output.", file=sys.stderr)
            return 1
        _refresh_swiftbar("sound")
        print("Audio Muted")
        return 0

    if args.cmd == "unmute":
        if not set_muted(False):
            print("Error: unable to unmute output.", file=sys.stderr)
            return 1
        _refresh_swiftbar("sound")
        print("Audio Unmuted")
        return 0

    if args.cmd == "mute-toggle":
        cur_muted = get_muted()
        next_muted = not bool(cur_muted)
        if not set_muted(next_muted):
            print("Error: unable to toggle mute.", file=sys.stderr)
            return 1
        _refresh_swiftbar("sound")
        print("Audio Muted" if next_muted else "Audio Unmuted")
        return 0

    if args.cmd == "position":
        return handle_media("position", delta=args.delta)

    if args.cmd in ("play-pause", "next", "previous", "stop", "shuffle-toggle"):
        return handle_media(args.cmd)

    if args.cmd == "status":
        return handle_status(args.json)

    return 1


if __name__ == "__main__":
    raise SystemExit(main())
