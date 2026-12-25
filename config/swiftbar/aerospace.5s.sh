#!/usr/bin/python3
# <bitbar.title>AeroSpace Workspaces & Windows</bitbar.title>
# <bitbar.desc>Shows active/occupied AeroSpace workspaces and open windows like swaybar</bitbar.desc>
# <swiftbar.hideAbout>true</swiftbar.hideAbout>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
# <swiftbar.hideLastUpdated>true</swiftbar.hideLastUpdated>
# <swiftbar.hideDisablePlugin>true</swiftbar.hideDisablePlugin>
# <swiftbar.hideSwiftBar>true</swiftbar.hideSwiftBar>

import importlib.util
import os
import shlex
import subprocess
import sys

AEROSPACE = "/usr/local/bin/aerospace"
MODE_HUD = "/Users/cashweaver/.local/bin/aerospace-mode-hud.py"
FONT = "FiraCodeNFM-Reg"

APP_SHORT = {
    "Google Chrome": "Chrome",
    "kitty": "kitty",
    "Finder": "Finder",
    "System Settings": "Settings",
    "Karabiner-Elements": "Karabiner",
    "SnipIt": "SnipIt",
    "Handy": "Handy",
}


def load_mode_guides():
    if not os.path.exists(MODE_HUD):
        return ()
    try:
        spec = importlib.util.spec_from_file_location("aerospace_mode_hud", MODE_HUD)
        if spec is None or spec.loader is None:
            return ()
        module = importlib.util.module_from_spec(spec)
        sys.modules[spec.name] = module
        spec.loader.exec_module(module)
        return tuple(getattr(module, "MODE_GUIDE_LIST", ()))
    except Exception:
        return ()


def run(args):
    p = subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
    if p.returncode != 0:
        return []
    return [line for line in p.stdout.splitlines() if line.strip()]


def main():
    focused_list = run([AEROSPACE, "list-workspaces", "--focused"])
    if not focused_list:
        print("AeroSpace off | color=#cc6666")
        print("---")
        print("Launch AeroSpace | bash=/usr/bin/open param1=-a param2=AeroSpace terminal=false")
        return

    focused = focused_list[0]
    mode_list = run([AEROSPACE, "list-modes", "--current"])
    mode = mode_list[0] if mode_list else "main"

    win_lines = run([
        AEROSPACE, "list-windows", "--all",
        "--format", "%{workspace}\t%{window-id}\t%{app-name}\t%{window-title}"
    ])

    ws_windows = {}
    for line in win_lines:
        parts = line.split("\t", 3)
        if len(parts) < 4:
            continue
        ws, wid, app, title = parts
        if title.startswith("rofi-popup"):
            continue
        ws_windows.setdefault(ws, []).append((wid, app, title))

    # Show all occupied workspaces plus the focused workspace
    shown = set(ws_windows.keys()) | {focused}

    def sort_key(ws):
        if ws.isdigit():
            return (0, int(ws), ws)
        return (1, 0, ws.lower())

    ordered = sorted(shown, key=sort_key)

    # Build compact swaybar-like workspace strip for the menu bar
    parts = []
    if mode and mode != "main":
        parts.append(f"<{mode.upper()}>")

    for ws in ordered:
        wins = ws_windows.get(ws, [])
        count = len(wins)
        if ws == focused:
            if count > 1:
                parts.append(f"[{ws}·{count}]")
            else:
                parts.append(f"[{ws}]")
        else:
            if count > 1:
                parts.append(f"{ws}·{count}")
            else:
                parts.append(ws)

    bar_text = "  ".join(parts)
    if len(bar_text) > 85:
        bar_text = bar_text[:82] + "…"

    color = "#de935f" if (mode and mode != "main") else "#81a2be"
    print(f"{bar_text} | font={FONT} size=12 color={color}")
    print("---")

    # Dropdown: full workspace & window listing (clickable to jump to any workspace or window)
    for ws in ordered:
        wins = ws_windows.get(ws, [])
        is_focused = ws == focused
        prefix = "▸ " if is_focused else "  "
        ws_color = "#81a2be" if is_focused else "#c5c8c6"
        header = f"{prefix}{ws} ({len(wins)})"
        print(
            f"{header} | font={FONT} size=12 color={ws_color} "
            f"bash={AEROSPACE} param1=workspace param2=-- param3={shlex.quote(ws)} "
            f"terminal=false refresh=true"
        )
        for wid, app, title in wins:
            short_app = APP_SHORT.get(app, app)
            display_title = title.replace("|", "¦")
            if display_title and display_title != app:
                item = f"    {short_app}: {display_title}"
            else:
                item = f"    {short_app}"
            if len(item) > 72:
                item = item[:69] + "…"
            print(
                f"{item} | font={FONT} size=11 color=#969896 "
                f"bash={AEROSPACE} param1=focus param2=--window-id param3={wid} "
                f"terminal=false refresh=true"
            )

    print("---")
    print(
        f"New / Open Bug Workspace (Mod+Shift+b) | "
        f"bash=/Users/cashweaver/.local/bin/rofi-popup.sh param1=bug terminal=false"
    )
    print(
        f"Workspace Picker (Mod+/) | "
        f"bash=/Users/cashweaver/.local/bin/rofi-popup.sh param1=workspace terminal=false"
    )
    mode_guides = load_mode_guides()
    if mode_guides:
        print(f"Mode Cheatsheet | font={FONT} size=12")
        for guide in mode_guides:
            safe_text = guide.text.replace("|", "¦")
            print(
                f"--{guide.shortcut:<12} {safe_text} | font={FONT} size=11 color=#c5c8c6 "
                f"bash={AEROSPACE} param1=mode param2={shlex.quote(guide.mode)} "
                f"terminal=false refresh=true"
            )
    print(
        f"Reload AeroSpace Config | "
        f"bash={AEROSPACE} param1=reload-config terminal=false refresh=true"
    )


if __name__ == "__main__":
    main()
