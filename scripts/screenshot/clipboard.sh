#!/usr/bin/env bash
set -euo pipefail
# Take a screenshot of the selected area

if [[ "${XDG_CURRENT_DESKTOP:-}" =~ ^sway ]]; then
  region="$(slurp)" || exit 0
  grim -g "$region" - | wl-copy
else
  maim -m 10 -s | xclip -selection clipboard -t image/png || exit 0
fi

notify-send -t 3000 "Screenshot copied to clipboard."
