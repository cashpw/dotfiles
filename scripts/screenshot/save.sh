#!/usr/bin/env bash
set -euo pipefail
# Take a screenshot of the selected area

save_dir="${XDG_PICTURES_DIR:-$HOME/Pictures}/screenshots"
mkdir -p "$save_dir"
out_file="${save_dir}/screenshot-$(date +%Y-%m-%d-%H-%M-%S).png"

if [[ "${XDG_CURRENT_DESKTOP:-}" =~ ^sway ]]; then
  region="$(slurp)" || exit 0
  grim -g "$region" "$out_file"
else
  maim -m 10 -s "$out_file" || exit 0
fi

notify-send -t 3000 "Screenshot saved."
