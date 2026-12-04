#!/usr/bin/env bash
set -euo pipefail
# Check for expected fonts. The user is expected to manually install missing fonts themselves.

script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" >/dev/null 2>&1 && pwd)"

has_font() {
  local font="$1"
  if command -v fc-list >/dev/null 2>&1; then
    fc-list | grep -Fi "$font" >/dev/null
  elif [ "$(uname -s)" = "Darwin" ] && command -v system_profiler >/dev/null 2>&1; then
    system_profiler SPFontsDataType 2>/dev/null | grep -Fi "$font" >/dev/null
  else
    echo "Warning: cannot check fonts (fc-list unavailable)." >&2
    return 0
  fi
}

for font_with_extension in "${script_dir}"/expected-fonts/*; do
  [ -e "$font_with_extension" ] || continue
  font=$(basename -- "$font_with_extension")
  font="${font%.*}"
  if ! has_font "$font"; then
    echo "Missing font: ${font}"
    sed 's/^/  /' "${script_dir}/expected-fonts/${font}.md"
  fi
done
