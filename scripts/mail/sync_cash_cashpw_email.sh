#!/usr/bin/env bash
set -euo pipefail

SECONDS=0
MAIL_DIR_PATH="${HOME}/mail/cash.cashpw"
LOG_FILE="${XDG_RUNTIME_DIR:-/tmp}/gmi-sync-log-cash.cashpw.txt"
LOCK_FILE="${XDG_RUNTIME_DIR:-/tmp}/gmi-sync-cash.cashpw.lock"
GMI="$(command -v gmi || echo "${HOME}/.local/bin/gmi")"

echo "[$(date +"%F %T%Z") cash@cashpw.com: Sync started]" >> "$LOG_FILE"

exec 9>"$LOCK_FILE"
if ! flock -n 9; then
  echo "Another sync is already in progress." >> "$LOG_FILE"
else
  cd "$MAIL_DIR_PATH"
  "$GMI" sync >> "$LOG_FILE" 2>&1
fi

duration=$SECONDS
echo "[$(date +"%F %T%Z") cash@cashpw.com: Sync ended after ($((duration / 60))min $((duration % 60))sec)]" >> "$LOG_FILE"
