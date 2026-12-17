#!/usr/bin/env bash
# Pick destination AeroSpace workspace for moving the focused window
# (replaces Sway $mod+Shift+/ rofi picker).
# Writes chosen workspace name to $1 (if given) or stdout.

set -euo pipefail

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:/opt/homebrew/bin:/opt/homebrew/sbin:${HOME}/.local/bin:${PATH}"
export FZF_DEFAULT_OPTS="--color=bg+:#373b41,bg:#1d1f21,spinner:#8abeb7,hl:#81a2be,fg:#c5c8c6,header:#969896,info:#f0c674,pointer:#81a2be,marker:#b5bd68,fg+:#ffffff,prompt:#81a2be,hl+:#81a2be --border=none --layout=reverse --height=100% --info=inline"

OUT_FILE="${1:-}"

LIST=$(/usr/bin/python3 - <<'PY'
import subprocess

def run(cmd):
    p = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
    return [line for line in p.stdout.splitlines() if line.strip()]

focused_list = run(["/usr/local/bin/aerospace", "list-workspaces", "--focused"])
focused = focused_list[0] if focused_list else ""
all_ws = run(["/usr/local/bin/aerospace", "list-workspaces", "--all"])
win_lines = run([
    "/usr/local/bin/aerospace", "list-windows", "--all",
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
    label = f"{app}: {title}" if title and title != app else app
    if len(label) > 48:
        label = label[:45] + "..."
    ws_windows.setdefault(ws, []).append(label)

def sort_key(ws):
    occupied = 0 if ws in ws_windows else 1
    is_num = 1 if ws.isdigit() else 0
    num_val = int(ws) if ws.isdigit() else 0
    return (occupied, is_num, num_val, ws.lower())

for ws in sorted(all_ws, key=sort_key):
    marker = "*" if ws == focused else " "
    wins = "  |  ".join(ws_windows.get(ws, []))
    summary = wins if wins else "(empty)"
    print(f"{ws}\t{marker} {ws:<16} {summary}")
PY
)

FZF_OUT=$(printf '%s\n' "$LIST" | fzf --with-nth=2 --delimiter=$'\t' \
  --print-query --expect=alt-enter \
  --prompt="Move to workspace > " \
  --header="[Enter] move window  [Alt-Enter] move to exact query  [Esc] cancel" || true)

QUERY=$(printf '%s\n' "$FZF_OUT" | /usr/bin/sed -n '1p')
KEY=$(printf '%s\n' "$FZF_OUT" | /usr/bin/sed -n '2p')
SELECTION=$(printf '%s\n' "$FZF_OUT" | /usr/bin/sed -n '3p')

if [ "$KEY" = "alt-enter" ]; then
  TARGET="$QUERY"
elif [ -n "$SELECTION" ]; then
  TARGET="${SELECTION%%$'\t'*}"
else
  TARGET="$QUERY"
fi

TARGET=$(printf '%s' "$TARGET" | /usr/bin/sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//')
[ -n "$TARGET" ] || exit 0

if [ -n "$OUT_FILE" ]; then
  printf '%s' "$TARGET" > "$OUT_FILE"
else
  printf '%s\n' "$TARGET"
fi
