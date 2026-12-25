#!/usr/bin/python3
"""Floating Tomorrow Night HUD banner for AeroSpace binding modes (zero third-party deps).

Triggered by AeroSpace's `on-mode-changed` hook: displays a non-activating,
click-through bottom HUD bar on the focused monitor with concise keybinding
reminders matching Sway's mode strip, and dismisses it on return to `main`.

Usage:
  aerospace-mode-hud.py                 Sync HUD with current AeroSpace mode
  aerospace-mode-hud.py --mode <name>   Show HUD for a specific mode (or hide for main)
  aerospace-mode-hud.py --hide          Dismiss any active HUD
  aerospace-mode-hud.py --list-json     Print mode guide definitions as JSON
  aerospace-mode-hud.py --print         Print mode guide table for terminal reference
"""

from __future__ import annotations

import argparse
from collections.abc import Mapping, Sequence
from dataclasses import dataclass
import fcntl
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import textwrap
import time
from types import MappingProxyType

AEROSPACE = "/usr/local/bin/aerospace"
OSASCRIPT = "/usr/bin/osascript"
HUD_MARKER = "--aerospace-mode-hud"


@dataclass(frozen=True)
class ModeGuide:
    mode: str
    shortcut: str
    prefix: str
    keys: str

    @property
    def text(self) -> str:
        return f"{self.prefix} {self.keys}"

    def to_dict(self) -> dict[str, str]:
        return {
            "mode": self.mode,
            "shortcut": self.shortcut,
            "prefix": self.prefix,
            "keys": self.keys,
            "text": self.text,
        }


MODE_GUIDE_LIST: tuple[ModeGuide, ...] = (
    ModeGuide(
        mode="brightness",
        shortcut="Mod+b",
        prefix="Brightness:",
        keys="(↑↓) ±5%, (1-0) 10-100%, (←→) Kbd ±10%, (k/K) Kbd off/on, (a) Auto",
    ),
    ModeGuide(
        mode="sound",
        shortcut="Mod+s",
        prefix="Sound:",
        keys="(h/;) ±15s, (j/k/l) Prev/Play/Next, (s/S) Stop/Shuf, (↑↓) ±2%, (1-0) Vol, (m/M) Mute",
    ),
    ModeGuide(
        mode="layout",
        shortcut="Mod+y",
        prefix="Layout:",
        keys="(h/v) Split, (t/a) Tiles/Acc, (f) Flat, (H/J/K/L) Join",
    ),
    ModeGuide(
        mode="resize",
        shortcut="Mod+r",
        prefix="Resize:",
        keys="(hjkl/arrows) ±50, (-/+) Smart, (b) Balance",
    ),
    ModeGuide(
        mode="screenshot",
        shortcut="Mod+Shift+s",
        prefix="Screenshot:",
        keys="(s) SnipIt, (c) Clipboard",
    ),
    ModeGuide(
        mode="system",
        shortcut="Mod+Delete",
        prefix="System:",
        keys="(l) Lock, (s) Sleep",
    ),
    ModeGuide(
        mode="service",
        shortcut="Mod+Shift+;",
        prefix="Service:",
        keys="(r) Flat, (f) Float, (d) 60Hz, (⌫) Close others, (Esc) Reload",
    ),
)

MODE_GUIDES: Mapping[str, ModeGuide] = MappingProxyType(
    {guide.mode: guide for guide in MODE_GUIDE_LIST}
)

JXA_HUD_SCRIPT = textwrap.dedent(
    """\
    ObjC.import("AppKit");
    ObjC.import("QuartzCore");

    function rgb(hex, alpha) {
      const r = ((hex >> 16) & 255) / 255.0;
      const g = ((hex >> 8) & 255) / 255.0;
      const b = (hex & 255) / 255.0;
      return $.NSColor.colorWithSRGBRedGreenBlueAlpha(r, g, b, alpha);
    }

    function pickScreen(targetName) {
      const screens = $.NSScreen.screens;
      if (!screens || screens.count === 0) {
        return $.NSScreen.mainScreen;
      }
      if (targetName) {
        for (let i = 0; i < screens.count; i++) {
          const s = screens.objectAtIndex(i);
          if (ObjC.unwrap(s.localizedName) === targetName) {
            return s;
          }
        }
      }
      const mouse = $.NSEvent.mouseLocation;
      for (let i = 0; i < screens.count; i++) {
        const s = screens.objectAtIndex(i);
        const f = s.frame;
        if (
          mouse.x >= f.origin.x &&
          mouse.x <= f.origin.x + f.size.width &&
          mouse.y >= f.origin.y &&
          mouse.y <= f.origin.y + f.size.height
        ) {
          return s;
        }
      }
      return $.NSScreen.mainScreen || screens.objectAtIndex(0);
    }

    function run(argv) {
      const prefix = argv.length > 0 ? String(argv[0]) : "";
      const keys = argv.length > 1 ? String(argv[1]) : "";
      const targetMonitor = argv.length > 2 ? String(argv[2]) : "";

      const app = $.NSApplication.sharedApplication;
      app.setActivationPolicy($.NSApplicationActivationPolicyAccessory);

      const font =
        $.NSFont.fontWithNameSize("FiraCodeNFM-Reg", 13) ||
        $.NSFont.monospacedSystemFontOfSizeWeight(13, $.NSFontWeightMedium);

      function makeLabel(text, color) {
        const lbl = $.NSTextField.labelWithString(text);
        lbl.setFont(font);
        lbl.setTextColor(color);
        lbl.setBezeled(false);
        lbl.setDrawsBackground(false);
        lbl.setEditable(false);
        lbl.setSelectable(false);
        lbl.setLineBreakMode($.NSLineBreakByTruncatingTail);
        lbl.sizeToFit;
        return lbl;
      }

      const prefixLabel = prefix.length > 0 ? makeLabel(prefix, rgb(0xde935f, 1.0)) : null;
      const keysLabel = makeLabel(keys, rgb(0xc5c8c6, 1.0));

      const padX = 18;
      const padY = 9;
      const gap = prefixLabel ? 8 : 0;
      const screen = pickScreen(targetMonitor);
      const vf = screen.visibleFrame;
      const maxWidth = Math.max(240, vf.size.width - 32);
      const prefixW = prefixLabel ? Math.ceil(prefixLabel.frame.size.width) + 2 : 0;
      const maxKeysW = Math.max(120, maxWidth - padX * 2 - prefixW - gap);
      const keysW = Math.min(Math.ceil(keysLabel.frame.size.width) + 4, maxKeysW);
      const textHeight = Math.ceil(
        Math.max(prefixLabel ? prefixLabel.frame.size.height : 0, keysLabel.frame.size.height)
      );
      const winW = padX * 2 + prefixW + gap + keysW;
      const winH = textHeight + padY * 2;
      const winX = Math.round(vf.origin.x + (vf.size.width - winW) / 2.0);
      const winY = Math.round(vf.origin.y + 18);

      const styleMask =
        $.NSWindowStyleMaskBorderless | $.NSWindowStyleMaskNonactivatingPanel;
      const panel = $.NSPanel.alloc.initWithContentRectStyleMaskBackingDefer(
        $.NSMakeRect(winX, winY, winW, winH),
        styleMask,
        $.NSBackingStoreBuffered,
        false
      );
      panel.setLevel($.NSStatusWindowLevel);
      panel.setCollectionBehavior(
        $.NSWindowCollectionBehaviorCanJoinAllSpaces |
          $.NSWindowCollectionBehaviorStationary |
          $.NSWindowCollectionBehaviorIgnoresCycle
      );
      panel.setOpaque(false);
      panel.setBackgroundColor($.NSColor.clearColor);
      panel.setHasShadow(true);
      panel.setIgnoresMouseEvents(true);
      panel.setHidesOnDeactivate(false);

      const content = $.NSView.alloc.initWithFrame($.NSMakeRect(0, 0, winW, winH));
      content.setWantsLayer(true);
      content.layer.setBackgroundColor(rgb(0x1d1f21, 0.96).CGColor);
      content.layer.setCornerRadius(8.0);
      content.layer.setBorderWidth(1.0);
      content.layer.setBorderColor(rgb(0xde935f, 0.85).CGColor);

      if (prefixLabel) {
        prefixLabel.setFrame($.NSMakeRect(padX, padY, prefixW, textHeight));
        content.addSubview(prefixLabel);
      }
      keysLabel.setFrame($.NSMakeRect(padX + prefixW + gap, padY, keysW, textHeight));
      content.addSubview(keysLabel);
      panel.setContentView(content);
      panel.orderFrontRegardless;

      app.run;
    }
    """
)


def guide_for_mode(mode: str) -> ModeGuide | None:
    cleaned = mode.strip()
    if not cleaned or cleaned == "main":
        return None
    if cleaned in MODE_GUIDES:
        return MODE_GUIDES[cleaned]
    return ModeGuide(
        mode=cleaned,
        shortcut="",
        prefix=f"{cleaned.capitalize()}:",
        keys="(Esc/⏎) Exit",
    )


def _runtime_paths() -> tuple[Path, Path]:
    cache_root = Path(os.environ.get("XDG_CACHE_HOME", Path.home() / ".cache"))
    cache_root.mkdir(parents=True, exist_ok=True)
    return cache_root / "aerospace-mode-hud.pid", cache_root / "aerospace-mode-hud.lock"


def _current_aerospace_mode() -> str:
    try:
        res = subprocess.run(
            [AEROSPACE, "list-modes", "--current"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=1.0,
            check=False,
        )
    except OSError:
        return "main"
    if res.returncode != 0:
        return "main"
    lines = [line.strip() for line in res.stdout.splitlines() if line.strip()]
    return lines[0] if lines else "main"


def _focused_monitor_name() -> str:
    try:
        res = subprocess.run(
            [AEROSPACE, "list-monitors", "--focused", "--format", "%{monitor-name}"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=1.0,
            check=False,
        )
    except OSError:
        return ""
    if res.returncode != 0:
        return ""
    lines = [line.strip() for line in res.stdout.splitlines() if line.strip()]
    return lines[0] if lines else ""


def _read_pid(pid_path: Path) -> int | None:
    try:
        raw = pid_path.read_text(encoding="utf-8").strip()
    except OSError:
        return None
    if not raw.isdigit():
        return None
    return int(raw)


def _write_pid(pid_path: Path, pid: int) -> None:
    fd, tmp_name = tempfile.mkstemp(
        prefix=".aerospace-mode-hud-", suffix=".tmp", dir=str(pid_path.parent)
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(f"{pid}\n")
        os.replace(tmp_name, pid_path)
    except OSError:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass


def _is_hud_process(pid: int) -> bool:
    try:
        res = subprocess.run(
            ["/bin/ps", "-p", str(pid), "-o", "command="],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=1.0,
            check=False,
        )
    except OSError:
        return False
    return res.returncode == 0 and HUD_MARKER in res.stdout


def stop_existing_hud(pid_path: Path) -> bool:
    pid = _read_pid(pid_path)
    try:
        pid_path.unlink(missing_ok=True)
    except OSError:
        pass
    if pid is None or not _is_hud_process(pid):
        return False
    try:
        os.kill(pid, signal.SIGTERM)
    except ProcessLookupError:
        return False
    except OSError:
        return False
    for _ in range(10):
        try:
            os.kill(pid, 0)
        except ProcessLookupError:
            return True
        except OSError:
            return True
        time.sleep(0.01)
    try:
        os.kill(pid, signal.SIGKILL)
    except OSError:
        pass
    return True


def spawn_hud(guide: ModeGuide, monitor_name: str, pid_path: Path) -> int:
    proc = subprocess.Popen(
        [
            OSASCRIPT,
            "-l",
            "JavaScript",
            "-e",
            JXA_HUD_SCRIPT,
            guide.prefix,
            guide.keys,
            monitor_name,
            HUD_MARKER,
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        start_new_session=True,
    )
    _write_pid(pid_path, proc.pid)
    return proc.pid


def sync_hud(override_mode: str | None = None, *, force_hide: bool = False) -> int:
    pid_path, lock_path = _runtime_paths()
    with open(lock_path, "a+", encoding="utf-8") as lock_file:
        fcntl.flock(lock_file.fileno(), fcntl.LOCK_EX)
        stop_existing_hud(pid_path)
        if force_hide:
            return 0
        mode = _current_aerospace_mode() if override_mode is None else override_mode
        guide = guide_for_mode(mode)
        if guide is None:
            return 0
        spawn_hud(guide, _focused_monitor_name(), pid_path)
        return 0


def format_guides_table(guides: Sequence[ModeGuide] = MODE_GUIDE_LIST) -> str:
    width = max((len(g.shortcut) for g in guides), default=0)
    return "\n".join(f"{g.shortcut:<{width}}  {g.text}" for g in guides)


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Floating HUD guide for AeroSpace binding modes"
    )
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--mode", help="Show HUD for a specific mode name (or hide for main)")
    group.add_argument("--hide", action="store_true", help="Dismiss any active mode HUD")
    group.add_argument("--list-json", action="store_true", help="Print mode guides as JSON")
    group.add_argument("--print", dest="print_table", action="store_true", help="Print mode guides")
    args = parser.parse_args(list(argv) if argv is not None else None)

    if args.list_json:
        print(json.dumps([g.to_dict() for g in MODE_GUIDE_LIST]))
        return 0
    if args.print_table:
        print(format_guides_table())
        return 0
    return sync_hud(override_mode=args.mode, force_hide=args.hide)


if __name__ == "__main__":
    raise SystemExit(main())
