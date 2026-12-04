#!/usr/bin/env bash
set -euo pipefail

bg_color="1d1f21"

if [[ "${XDG_CURRENT_DESKTOP:-}" =~ ^sway ]]; then
  swaylock -f --ignore-empty-password --color="$bg_color"
else
  i3lock --ignore-empty-password --color="$bg_color"
fi
