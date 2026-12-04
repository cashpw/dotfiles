#!/usr/bin/env bash
set -euo pipefail

if compgen -G "/sys/class/power_supply/BAT*" >/dev/null; then
  "$HOME/.scripts/utility/lock.sh" && systemctl suspend
else
  "$HOME/.scripts/utility/lock.sh"
fi
