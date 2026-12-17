#!/usr/bin/python3
# <bitbar.title>Sound & Media</bitbar.title>
# <bitbar.desc>Shows output volume, mute state, and active media playback controls</bitbar.desc>
# <swiftbar.hideAbout>true</swiftbar.hideAbout>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
# <swiftbar.hideLastUpdated>true</swiftbar.hideLastUpdated>
# <swiftbar.hideDisablePlugin>true</swiftbar.hideDisablePlugin>
# <swiftbar.hideSwiftBar>true</swiftbar.hideSwiftBar>

from __future__ import annotations

import json
import subprocess

SOUND_CTL = "/Users/cashweaver/.local/bin/sound-ctl.py"
FONT = "FiraCodeNFM-Reg"

VOL_MUTED = "\U000f075f"
VOL_ICONS = ("\U000f057f", "\U000f0580", "\U000f057e")
MUSIC_ICON = "\U000f075a"
PLAY_ICON = "\U000f040a"
PAUSE_ICON = "\U000f03e4"


def _vol_icon(volume: int | None, muted: bool | None) -> str:
    if muted or volume == 0:
        return VOL_MUTED
    if volume is None:
        return VOL_ICONS[1]
    if volume <= 33:
        return VOL_ICONS[0]
    if volume <= 66:
        return VOL_ICONS[1]
    return VOL_ICONS[2]


def _truncate(text: str, limit: int = 34) -> str:
    clean = text.replace("|", "¦").strip()
    if len(clean) <= limit:
        return clean
    return clean[: limit - 1] + "…"


def main() -> None:
    res = subprocess.run(
        ["/usr/bin/python3", SOUND_CTL, "status", "--json"],
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        text=True,
        timeout=3.0,
        check=False,
    )
    if res.returncode != 0 or not res.stdout.strip():
        print(f"{VOL_MUTED} -- | font={FONT} size=12 color=#969896")
        print("---")
        print("Sound helper unavailable | color=#cc6666")
        return

    data = json.loads(res.stdout)
    volume = data.get("volume")
    muted = data.get("muted")
    device = (data.get("device") or "Unknown").replace("|", "¦")
    player = data.get("player")

    icon = _vol_icon(volume, muted)
    vol_label = "muted" if muted else (f"{volume}%" if volume is not None else "n/a")
    bar_color = "#969896" if muted else "#81a2be"

    bar_parts = []
    if player and player.get("track"):
        state = player.get("state")
        p_icon = PLAY_ICON if state == "playing" else PAUSE_ICON
        track = player.get("track", "")
        artist = player.get("artist", "")
        combo = f"{track} · {artist}" if artist else track
        bar_parts.append(f"{MUSIC_ICON} {_truncate(combo)} {p_icon}")
    bar_parts.append(f"{icon} {vol_label}")

    print(f"{'  '.join(bar_parts)} | font={FONT} size=12 color={bar_color}")
    print("---")
    print(f"Output: {device} ({vol_label}) | font={FONT} size=12 color=#c5c8c6")

    if player:
        p_name = player.get("player", "Player")
        state = player.get("state", "unknown")
        track = (player.get("track") or "").replace("|", "¦")
        artist = (player.get("artist") or "").replace("|", "¦")
        shuffle_on = bool(player.get("shuffle"))
        if track:
            now = f"{track} — {artist}" if artist else track
            print(f"{p_name} [{state}]: {_truncate(now, 56)} | font={FONT} size=11 color=#969896")
        print("---")
        print(
            f"Play / Pause (k) | bash=/usr/bin/python3 param1={SOUND_CTL} "
            f"param2=play-pause terminal=false refresh=true"
        )
        print(
            f"Next Track (l) | bash=/usr/bin/python3 param1={SOUND_CTL} "
            f"param2=next terminal=false refresh=true"
        )
        print(
            f"Previous Track (j) | bash=/usr/bin/python3 param1={SOUND_CTL} "
            f"param2=previous terminal=false refresh=true"
        )
        print(
            f"Seek -15s (h) | bash=/usr/bin/python3 param1={SOUND_CTL} "
            f"param2=position param3=15- terminal=false refresh=true"
        )
        print(
            f"Seek +15s (;) | bash=/usr/bin/python3 param1={SOUND_CTL} "
            f"param2=position param3=15+ terminal=false refresh=true"
        )
        print(
            f"Toggle Shuffle (S): {'On' if shuffle_on else 'Off'} | "
            f"bash=/usr/bin/python3 param1={SOUND_CTL} param2=shuffle-toggle terminal=false refresh=true"
        )

    print("---")
    print(
        f"{'Unmute (M)' if muted else 'Mute (m)'} | bash=/usr/bin/python3 "
        f"param1={SOUND_CTL} param2={'unmute' if muted else 'mute'} terminal=false refresh=true"
    )
    print(
        f"Volume +2% (Up) | bash=/usr/bin/python3 param1={SOUND_CTL} "
        f"param2=volume-up param3=2 terminal=false refresh=true"
    )
    print(
        f"Volume -2% (Down) | bash=/usr/bin/python3 param1={SOUND_CTL} "
        f"param2=volume-down param3=2 terminal=false refresh=true"
    )
    print(f"Set Volume | font={FONT} size=12")
    for pct in (100, 80, 60, 50, 40, 30, 20, 10):
        print(
            f"--{pct}% | bash=/usr/bin/python3 param1={SOUND_CTL} "
            f"param2=volume-set param3={pct} terminal=false refresh=true"
        )


if __name__ == "__main__":
    main()
