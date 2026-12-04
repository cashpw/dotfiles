#!/usr/bin/env bash
set -euo pipefail
# Check for expected programs. The user is expected to manually install missing programs themselves.

script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" >/dev/null 2>&1 && pwd)"

for program_with_extension in "${script_dir}"/expected-programs/*; do
  [ -e "$program_with_extension" ] || continue
  program=$(basename -- "$program_with_extension")
  program="${program%.*}"
  if ! command -v "$program" >/dev/null 2>&1; then
    echo "Missing program: ${program}"
    sed 's/^/  /' "${script_dir}/expected-programs/${program}.md"
  fi
done
