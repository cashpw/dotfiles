#!/usr/bin/env bash
# Bug workspace picker (replaces Sway $mod+Shift+b):
# Picks an existing shpool/workspace or issue workspace (showing cached issue titles
# when available) or a new bug ID / workspace name and writes it to $1 (or stdout).
# rofi-popup.sh resolves the bug title, AeroSpace workspace name, and kitty/shpool launch.

set -euo pipefail

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:/opt/homebrew/bin:/opt/homebrew/sbin:${HOME}/.local/bin:${PATH}"
export FZF_DEFAULT_OPTS="--color=bg+:#373b41,bg:#1d1f21,spinner:#8abeb7,hl:#81a2be,fg:#c5c8c6,header:#969896,info:#f0c674,pointer:#81a2be,marker:#b5bd68,fg+:#ffffff,prompt:#81a2be,hl+:#81a2be --border=none --layout=reverse --height=100% --info=inline"

OUT_FILE="${1:-}"
if [ -r "${HOME}/.config/dotfiles-local/cloudtop.env" ]; then
  # shellcheck disable=SC1091
  . "${HOME}/.config/dotfiles-local/cloudtop.env"
fi

REMOTE_HOST="${CLOUDTOP_HOST:?Set CLOUDTOP_HOST in ~/.config/dotfiles-local/cloudtop.env}"
WORK_CLIENTS_DIR="${WORK_CLIENTS_DIR:-}"
CACHE_DIR="${XDG_CACHE_HOME:-$HOME/.cache}"
CACHE_DIR="${CACHE_DIR/#\~/$HOME}"
CACHE_FILE="${CACHE_DIR}/bug-workspaces.txt"
TITLE_CACHE="${CACHE_DIR}/bug-titles.tsv"
mkdir -p "$CACHE_DIR"

refresh_cache_sync() {
  local tmp="${CACHE_FILE}.tmp.$$"
  {
    /usr/local/bin/aerospace list-workspaces --all 2>/dev/null \
      | /usr/bin/grep -vE '^[0-9]+$' || true
    /usr/local/bin/ssh -o BatchMode=yes -o ConnectTimeout=5 "$REMOTE_HOST" \
      'export PATH="$HOME/.local/bin:$PATH"; shpool list 2>/dev/null | awk "NR>1 {print \$1}"; '"${WORK_CLIENTS_DIR:+ls -1t '$WORK_CLIENTS_DIR' 2>/dev/null}" \
      2>/dev/null || true
  } | /usr/bin/awk 'NF && !seen[$0]++' > "$tmp"

  if [ -s "$tmp" ]; then
    /bin/mv -f "$tmp" "$CACHE_FILE"
  else
    /bin/rm -f "$tmp"
  fi
}

if [ ! -s "$CACHE_FILE" ]; then
  refresh_cache_sync || true
else
  # Detach cache refresh in its own session so kitty closing won't interrupt it
  /usr/bin/python3 -c '
import subprocess, sys
subprocess.Popen(
    ["/bin/bash", "-c", sys.argv[1]],
    stdin=subprocess.DEVNULL,
    stdout=subprocess.DEVNULL,
    stderr=subprocess.DEVNULL,
    start_new_session=True,
)
' '
export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:${PATH}"
CACHE_FILE="'"$CACHE_FILE"'"
TMP="${CACHE_FILE}.tmp.$$"
{
  /usr/local/bin/aerospace list-workspaces --all 2>/dev/null | /usr/bin/grep -vE "^[0-9]+$" || true
  /usr/local/bin/ssh -o BatchMode=yes -o ConnectTimeout=5 "'"$REMOTE_HOST"'" \
    "export PATH=\"\$HOME/.local/bin:\$PATH\"; shpool list 2>/dev/null | awk \"NR>1 {print \\\$1}\"; ${WORK_CLIENTS_DIR:+ls -1t '$WORK_CLIENTS_DIR' 2>/dev/null}" \
    2>/dev/null || true
} | /usr/bin/awk "NF && !seen[\$0]++" > "$TMP"
[ -s "$TMP" ] && /bin/mv -f "$TMP" "$CACHE_FILE" || /bin/rm -f "$TMP"
'
fi

[ -f "$CACHE_FILE" ] || /usr/bin/touch "$CACHE_FILE"

# Format candidates with any cached bug titles so users can search by ID or title words
LIST=$(/usr/bin/python3 - "$CACHE_FILE" "$TITLE_CACHE" <<'PY'
import os, re, sys

ws_path, title_path = sys.argv[1], sys.argv[2]
titles = {}
if os.path.exists(title_path):
    with open(title_path, "r", encoding="utf-8", errors="replace") as f:
        for line in f:
            parts = line.rstrip("\n").split("\t", 1)
            if len(parts) == 2 and parts[0] and parts[1]:
                titles[parts[0]] = parts[1]

seen = set()
if os.path.exists(ws_path):
    with open(ws_path, "r", encoding="utf-8", errors="replace") as f:
        for line in f:
            ws = line.strip()
            if not ws or ws in seen:
                continue
            seen.add(ws)
            m = re.match(r"^(?:b|bug-)([0-9]{5,})(?:[-_].*)?$", ws, re.IGNORECASE)
            title = titles.get(m.group(1), "") if m else ""
            if title:
                print(f"{ws}\t{ws:<26} {title}")
            else:
                print(f"{ws}\t{ws}")
PY
)

FZF_OUT=$(printf '%s\n' "$LIST" | fzf --with-nth=2 --delimiter=$'\t' \
  --print-query --expect=alt-enter \
  --prompt="Bug workspace > " \
  --header="[Enter] open/create (e.g. 123456789 or b123456789)  [Alt-Enter] exact query" || true)

QUERY=$(printf '%s\n' "$FZF_OUT" | /usr/bin/sed -n '1p')
KEY=$(printf '%s\n' "$FZF_OUT" | /usr/bin/sed -n '2p')
SELECTION=$(printf '%s\n' "$FZF_OUT" | /usr/bin/sed -n '3p')

if [ "$KEY" = "alt-enter" ]; then
  WS="$QUERY"
elif [ -n "$SELECTION" ]; then
  WS="${SELECTION%%$'\t'*}"
else
  WS="$QUERY"
fi

WS=$(printf '%s' "$WS" | /usr/bin/sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//')
[ -n "$WS" ] || exit 0

if [ -n "$OUT_FILE" ]; then
  printf '%s' "$WS" > "$OUT_FILE"
else
  printf '%s\n' "$WS"
fi
