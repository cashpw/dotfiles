#!/usr/bin/env zsh

# Work configuration
alias jetski-cli='/google/bin/releases/jetski-devs/tools/cli'

# Send desktop notification over SSH reverse tunnel
remote_notify() {
  local msg="${1:-Alert from Cloudtop}"
  echo "$msg" | socat - TCP:localhost:46441 2>/dev/null || true
}
alias notify-send='remote_notify'
