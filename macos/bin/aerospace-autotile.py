#!/usr/bin/python3
"""Alternating horizontal/vertical auto-splitter for AeroSpace (Option 1).

Triggered via [[on-window-detected]] whenever a new window opens after AeroSpace
startup. Keeps AeroSpace's container normalizations enabled (no ghost containers)
by using `join-with` on the newly detected window:

  - 1 tiled window:  fills the workspace
  - 2 tiled windows: splits along the root orientation (H on landscape, V on portrait)
  - 3+ tiled windows:
      * parent is h_tiles -> `join-with left`  (nests [prev, new] into v_tiles)
      * parent is v_tiles -> `join-with up`    (nests [prev, new] into h_tiles)

Floating windows and accordion containers are left untouched.
Uses only macOS built-in /usr/bin/python3 and /usr/local/bin/aerospace.
"""

from __future__ import annotations

import fcntl
import json
import os
import subprocess
import sys

AEROSPACE = "/usr/local/bin/aerospace"
LOCK_PATH = "/tmp/aerospace-autotile.lock"
LOG_PATH = "/tmp/aerospace-autotile.log"
DEBUG = os.environ.get("AEROSPACE_AUTOTILE_DEBUG", "") == "1"


def log(msg: str) -> None:
    if not DEBUG:
        return
    try:
        with open(LOG_PATH, "a", encoding="utf-8") as f:
            f.write(msg + "\n")
    except OSError:
        pass


def run_aerospace(args: list[str], timeout: float = 2.0) -> subprocess.CompletedProcess:
    return subprocess.run(
        [AEROSPACE, *args],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=timeout,
    )


def resolve_window_id() -> int | None:
    raw = sys.argv[1].strip() if len(sys.argv) > 1 else os.environ.get("AEROSPACE_WINDOW_ID", "").strip()
    if not raw:
        res = run_aerospace(["list-windows", "--focused", "--format", "%{window-id}"])
        if res.returncode == 0:
            raw = res.stdout.strip().splitlines()[0] if res.stdout.strip() else ""
    try:
        return int(raw)
    except (ValueError, TypeError):
        return None


def main() -> int:
    win_id = resolve_window_id()
    if win_id is None:
        log("skip: no window id")
        return 0

    with open(LOCK_PATH, "w", encoding="utf-8") as lock_file:
        fcntl.flock(lock_file.fileno(), fcntl.LOCK_EX)

        res = run_aerospace([
            "list-windows",
            "--all",
            "--format",
            "%{window-id}%{workspace}%{window-parent-container-layout}",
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

        target = next((w for w in windows if w.get("window-id") == win_id), None)
        if not target:
            log(f"skip: window {win_id} not found")
            return 0

        layout = target.get("window-parent-container-layout")
        workspace = target.get("workspace")
        if layout not in ("h_tiles", "v_tiles"):
            log(f"skip: window {win_id} layout={layout!r}")
            return 0

        tiled_count = sum(
            1
            for w in windows
            if w.get("workspace") == workspace
            and w.get("window-parent-container-layout") in ("h_tiles", "v_tiles")
        )
        if tiled_count < 3:
            log(f"skip: ws={workspace!r} tiled_count={tiled_count} (<3)")
            return 0

        direction = "left" if layout == "h_tiles" else "up"
        join_res = run_aerospace(["join-with", "--window-id", str(win_id), direction])
        log(
            f"join-with win={win_id} ws={workspace!r} layout={layout} "
            f"tiled={tiled_count} dir={direction} rc={join_res.returncode} "
            f"err={join_res.stderr.strip()!r}"
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
