#!/usr/bin/env bash
# AeroSpace workspace + window picker (replaces Sway $mod+/ rofi picker).
# Writes chosen workspace name to $1 (if given) or stdout.

set -euo pipefail

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:/opt/homebrew/bin:/opt/homebrew/sbin:${HOME}/.local/bin:${PATH}"
export FZF_DEFAULT_OPTS="--color=bg+:#373b41,bg:#1d1f21,spinner:#8abeb7,hl:#81a2be,fg:#c5c8c6,header:#969896,info:#f0c674,pointer:#81a2be,marker:#b5bd68,fg+:#ffffff,prompt:#81a2be,hl+:#81a2be --border=none --layout=reverse --height=100% --info=inline"

OUT_FILE="${1:-}"
PROMPT="${ROFI_WORKSPACE_PROMPT:-Workspace > }"
HEADER="${ROFI_WORKSPACE_HEADER:-[Enter] switch/create  [Alt-Enter] exact  [Esc] cancel  |  ● active  ⚑ attention  ○ resting}"

SCRIPT_PATH="${BASH_SOURCE[0]}"
SCRIPT_DIR="$(cd "$(dirname "$SCRIPT_PATH")" && pwd)"
LIST_HELPER="${SCRIPT_DIR}/rofi-workspace-list.py"
if [ ! -x "$LIST_HELPER" ]; then
  LIST_HELPER="$(/usr/bin/python3 -c 'import os, sys; print(os.path.join(os.path.dirname(os.path.realpath(sys.argv[1])), "rofi-workspace-list.py"))' "$SCRIPT_PATH")"
fi

LIST=$("$LIST_HELPER" aerospace)

FZF_OUT=$(printf '%s\n' "$LIST" | fzf --ansi --with-nth=2 --delimiter=$'\t' \
  --print-query --expect=alt-enter \
  --prompt="$PROMPT" \
  --header="$HEADER" || true)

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
