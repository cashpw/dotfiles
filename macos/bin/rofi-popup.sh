#!/usr/bin/env bash
# Launch a floating Tomorrow Night kitty+fzf popup (rofi replacement on macOS),
# wait for the picker to exit, and run the chosen action cleanly outside kitty
# (avoiding PTY teardown killing child processes).
#
# Usage: rofi-popup.sh <apps|workspace|move|bug>

set -euo pipefail

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:/opt/homebrew/bin:/opt/homebrew/sbin:${HOME}/.local/bin:${PATH}"

MODE="${1:-}"
BIN_DIR="${HOME}/.local/bin"
LOG_FILE="/tmp/rofi-popup.log"

case "$MODE" in
  apps)
    LABEL="Apps"
    SCRIPT="${BIN_DIR}/rofi-apps.sh"
    COLS="92"
    ;;
  workspace)
    LABEL="Workspace"
    SCRIPT="${BIN_DIR}/rofi-workspace.sh"
    COLS="130"
    ;;
  move)
    LABEL="Move to Workspace"
    SCRIPT="${BIN_DIR}/rofi-move-to-workspace.sh"
    COLS="130"
    ;;
  bug)
    LABEL="Bug Workspace"
    SCRIPT="${BIN_DIR}/rofi-bug-workspace.sh"
    COLS="130"
    ;;
  *)
    echo "Usage: $(basename "$0") <apps|workspace|move|bug>" >&2
    exit 1
    ;;
esac

# Capture currently focused window ID before the popup takes focus (needed for `move` and monitor lookup)
ORIG_WIN=$(/usr/local/bin/aerospace list-windows --focused --format '%{window-id}' 2>/dev/null | /usr/bin/head -n 1 || true)

RESULT_FILE=$(/usr/bin/mktemp /tmp/rofi-popup.XXXXXX)
trap '/bin/rm -f "$RESULT_FILE"' EXIT

SCRIPT_PATH="${BASH_SOURCE[0]}"
SCRIPT_DIR="$(cd "$(dirname "$SCRIPT_PATH")" && pwd)"
POPUP_LAUNCHER="${SCRIPT_DIR}/rofi-popup-window.py"
if [ ! -x "$POPUP_LAUNCHER" ]; then
  POPUP_LAUNCHER="$(/usr/bin/python3 -c 'import os, sys; print(os.path.join(os.path.dirname(os.path.realpath(sys.argv[1])), "rofi-popup-window.py"))' "$SCRIPT_PATH")"
fi

# Run a dedicated foreground kitty window (no --single-instance) centered on the active display.
"$POPUP_LAUNCHER" \
  --title "rofi-popup: ${LABEL}" \
  --cols "$COLS" \
  --rows 22 \
  --orig-win "$ORIG_WIN" \
  -- "$SCRIPT" "$RESULT_FILE" 2>>"$LOG_FILE" || true

[ -s "$RESULT_FILE" ] || exit 0
RESULT=$(/bin/cat "$RESULT_FILE")
[ -n "$RESULT" ] || exit 0

case "$MODE" in
  apps)
    case "$RESULT" in
      /Applications/Emacs.app)
        /usr/local/bin/emacsclient -c -n -F '((undecorated . t))' -a "" 2>>"$LOG_FILE"
        ;;
      *)
        /usr/bin/open "$RESULT" 2>>"$LOG_FILE"
        ;;
    esac
    ;;
  workspace)
    /usr/local/bin/aerospace workspace -- "$RESULT" 2>>"$LOG_FILE"
    /usr/bin/open -g "swiftbar://refreshplugin?name=aerospace" >/dev/null 2>&1 || true
    ;;
  move)
    if [ -n "$ORIG_WIN" ]; then
      /usr/local/bin/aerospace move-node-to-workspace --window-id "$ORIG_WIN" -- "$RESULT" 2>>"$LOG_FILE"
    else
      /usr/local/bin/aerospace move-node-to-workspace -- "$RESULT" 2>>"$LOG_FILE"
    fi
    /usr/bin/open -g "swiftbar://refreshplugin?name=aerospace" >/dev/null 2>&1 || true
    ;;
  bug)
    /usr/bin/python3 - "$RESULT" <<'PY' 2>>"$LOG_FILE"
import os
import re
import subprocess
import sys

raw = sys.argv[1].strip()
if not raw:
    sys.exit(0)

def load_cloudtop_env():
    env_path = os.path.expanduser("~/.config/dotfiles-local/cloudtop.env")
    if not os.path.isfile(env_path):
        return {}
    values = {}
    with open(env_path, encoding="utf-8") as fh:
        for raw_line in fh:
            line = raw_line.strip()
            if not line or line.startswith("#"):
                continue
            if line.startswith("export "):
                line = line[len("export "):].strip()
            if "=" in line:
                k, v = line.split("=", 1)
                values[k.strip()] = v.strip().strip('"').strip("'")
    return values

remote_host = os.environ.get("CLOUDTOP_HOST") or load_cloudtop_env().get("CLOUDTOP_HOST", "")
if not remote_host:
    raise SystemExit("CLOUDTOP_HOST is not set; configure ~/.config/dotfiles-local/cloudtop.env")
cache_dir = os.path.expanduser(os.environ.get("XDG_CACHE_HOME", "~/.cache"))
os.makedirs(cache_dir, exist_ok=True)
title_cache_path = os.path.join(cache_dir, "bug-titles.tsv")
ws_cache_path = os.path.join(cache_dir, "bug-workspaces.txt")

def run(cmd, timeout=None):
    return subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, timeout=timeout)

def extract_bug_id(text):
    # Matches: 123456789, b123456789, b/123456789, b123456789-some-slug,
    # bug-123456789-..., or https://issues.example.com/issues/123456789
    m = re.match(r"^(?:https?://[^/]+/issues/|b/|bug[-/]|b)?([0-9]{5,})(?:[-_].*)?$", text, re.IGNORECASE)
    return m.group(1) if m else None

def load_title_cache():
    titles = {}
    if os.path.exists(title_cache_path):
        with open(title_cache_path, "r", encoding="utf-8", errors="replace") as f:
            for line in f:
                parts = line.rstrip("\n").split("\t", 1)
                if len(parts) == 2 and parts[0] and parts[1]:
                    titles[parts[0]] = parts[1]
    return titles

def save_title_cache(titles):
    tmp = f"{title_cache_path}.tmp.{os.getpid()}"
    with open(tmp, "w", encoding="utf-8") as f:
        for k, v in titles.items():
            f.write(f"{k}\t{v}\n")
    os.replace(tmp, title_cache_path)

def fetch_bug_summary(bug_id):
    titles = load_title_cache()
    if bug_id in titles:
        return titles[bug_id]
    try:
        res = run(
            [
                "/usr/local/bin/ssh",
                "-o", "BatchMode=yes",
                "-o", "ConnectTimeout=5",
                remote_host,
                f'bugged search --columns=summary "id:{bug_id}"',
            ],
            timeout=8,
        )
        if res.returncode == 0:
            lines = [ln.strip() for ln in res.stdout.splitlines() if ln.strip()]
            if len(lines) >= 2:
                summary = lines[1]
                titles[bug_id] = summary
                save_title_cache(titles)
                return summary
    except Exception:
        pass
    return ""

def slug_first_words(summary, max_words=4, max_chars=28):
    # Keep alphanumeric words, join with hyphens
    words = re.findall(r"[A-Za-z0-9]+", summary)
    if not words:
        return ""
    chosen = []
    length = 0
    for w in words[:max_words]:
        add = len(w) + (1 if chosen else 0)
        if chosen and length + add > max_chars:
            break
        chosen.append(w)
        length += add
    return "-".join(chosen)

bug_id = extract_bug_id(raw)
if bug_id:
    client_name = f"b{bug_id}"
    summary = fetch_bug_summary(bug_id)

    # Reuse existing AeroSpace workspace for this bug if one already exists
    existing_ws = ""
    ws_res = run(["/usr/local/bin/aerospace", "list-workspaces", "--all"])
    if ws_res.returncode == 0:
        pat = re.compile(rf"^b{re.escape(bug_id)}(?:[-_].*)?$")
        for line in ws_res.stdout.splitlines():
            w = line.strip()
            if pat.match(w):
                existing_ws = w
                break

    if existing_ws:
        ws_name = existing_ws
    else:
        slug = slug_first_words(summary)
        ws_name = f"{client_name}-{slug}" if slug else client_name

    win_title = f"{client_name}: {summary}" if summary else client_name
else:
    client_name = raw
    ws_name = raw
    win_title = raw

# Update MRU workspace cache with canonical client_name
entries = [client_name]
if os.path.exists(ws_cache_path):
    with open(ws_cache_path, "r", encoding="utf-8", errors="replace") as f:
        for line in f:
            val = line.strip()
            if val and val != client_name and val != raw:
                entries.append(val)
tmp_ws = f"{ws_cache_path}.mru.{os.getpid()}"
with open(tmp_ws, "w", encoding="utf-8") as f:
    for e in entries:
        f.write(e + "\n")
os.replace(tmp_ws, ws_cache_path)

# Switch AeroSpace to the bug workspace and launch a single kitty window if empty
run(["/usr/local/bin/aerospace", "workspace", "--", ws_name])
cnt_res = run(["/usr/local/bin/aerospace", "list-windows", "--workspace", ws_name, "--count"])
try:
    count = int(cnt_res.stdout.strip())
except ValueError:
    count = 0

if count == 0:
    subprocess.Popen(
        [
            "/Applications/kitty.app/Contents/MacOS/kitty",
            "--single-instance",
            "--title", win_title,
            "-d", os.path.expanduser("~"),
            os.path.expanduser("~/.local/bin/shpool-cloudtop.sh"),
            client_name,
            f"dir:{client_name}",
            win_title,
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        start_new_session=True,
    )
PY
    /usr/bin/open -g "swiftbar://refreshplugin?name=aerospace" >/dev/null 2>&1 || true
    ;;
esac
