#!/usr/bin/env bash
# Pick destination AeroSpace workspace for moving the focused window
# (replaces Sway $mod+Shift+/ rofi picker).
# Writes chosen workspace name to $1 (if given) or stdout.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
export ROFI_WORKSPACE_PROMPT="Move to workspace > "
export ROFI_WORKSPACE_HEADER="[Enter] move window  [Alt-Enter] move to exact query  [Esc] cancel"
exec "${SCRIPT_DIR}/rofi-workspace.sh" "$@"
