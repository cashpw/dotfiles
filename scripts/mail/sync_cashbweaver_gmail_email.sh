#!/usr/bin/env bash
set -euo pipefail

SECONDS=0
MAIL_DIR_PATH="${HOME}/mail/cashbweaver.gmail"
LOG_FILE="${XDG_RUNTIME_DIR:-/tmp}/gmi-sync-log-cashbweaver.gmail.txt"
LOCK_FILE="${XDG_RUNTIME_DIR:-/tmp}/gmi-sync-cashbweaver.gmail.lock"
GMI="$(command -v gmi || echo "${HOME}/.local/bin/gmi")"

echo "[$(date +"%F %T%Z") cashbweaver@gmail.com: Sync started]" >> "$LOG_FILE"

exec 9>"$LOCK_FILE"
if ! flock -n 9; then
  echo "Another sync is already in progress." >> "$LOG_FILE"
else
  cd "$MAIL_DIR_PATH"
  "$GMI" sync >> "$LOG_FILE" 2>&1
fi

duration=$SECONDS
echo "[$(date +"%F %T%Z") cashbweaver@gmail.com: Sync ended after ($((duration / 60))min $((duration % 60))sec)]" >> "$LOG_FILE"
