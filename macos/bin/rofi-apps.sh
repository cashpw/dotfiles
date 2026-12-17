#!/usr/bin/env bash
# rofi -show drun picker using fzf inside a floating kitty popup.
# Writes chosen .app path to $1 (if given) or stdout.

set -euo pipefail

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:/opt/homebrew/bin:/opt/homebrew/sbin:${HOME}/.local/bin:${PATH}"
export FZF_DEFAULT_OPTS="--color=bg+:#373b41,bg:#1d1f21,spinner:#8abeb7,hl:#81a2be,fg:#c5c8c6,header:#969896,info:#f0c674,pointer:#81a2be,marker:#b5bd68,fg+:#ffffff,prompt:#81a2be,hl+:#81a2be --border=none --layout=reverse --height=100% --info=inline"

OUT_FILE="${1:-}"

APP_DIRS=()
for d in \
  "/Applications" \
  "/Applications/Utilities" \
  "/System/Applications" \
  "/System/Applications/Utilities" \
  "${HOME}/Applications" \
  "${HOME}/Applications/Chrome Apps.localized"; do
  [ -d "$d" ] && APP_DIRS+=("$d")
done

LIST=$(
  {
    /usr/bin/find "${APP_DIRS[@]}" -maxdepth 2 -name "*.app" ! -name ".*" -prune 2>/dev/null || true
    [ -d "/System/Library/CoreServices/Finder.app" ] && echo "/System/Library/CoreServices/Finder.app"
  } | /usr/bin/python3 -c '
import os, sys
seen = {}
for line in sys.stdin:
    path = line.strip()
    if not path:
        continue
    name = os.path.basename(path)
    if name.startswith("."):
        continue
    if name.endswith(".app"):
        name = name[:-4]
    key = name.lower()
    if key not in seen:
        seen[key] = (name, path)
for name, path in sorted(seen.values(), key=lambda x: x[0].lower()):
    print(f"{name}\t{path}")
'
)

CHOICE=$(printf '%s\n' "$LIST" | fzf --with-nth=1 --delimiter=$'\t' \
  --prompt="App > " \
  --header="[Enter] launch  [Esc] cancel" || true)

[ -n "$CHOICE" ] || exit 0
APP_PATH="${CHOICE#*$'\t'}"

if [ -n "$OUT_FILE" ]; then
  printf '%s' "$APP_PATH" > "$OUT_FILE"
else
  printf '%s\n' "$APP_PATH"
fi
