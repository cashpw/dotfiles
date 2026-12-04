#!/usr/bin/env bash
#
# Synchronize local lieer-managed email
set -euo pipefail

MAIL_DIR_NAME="${1:?Usage: $0 <mail-dir-name>}"
SECONDS=0
MAIL_DIR_PATH="${HOME}/mail/${MAIL_DIR_NAME}"
# Store the last time we updated local mail within the mail directory
LAST_UPDATE_PATH="${MAIL_DIR_PATH}/last-update.txt"
LOG_FILE="${XDG_RUNTIME_DIR:-/tmp}/gmi-sync-log-${MAIL_DIR_NAME}.txt"
LOCK_DIR="${XDG_RUNTIME_DIR:-/tmp}/gmi-sync-${MAIL_DIR_NAME}.lock.d"
LOCK_ACQUIRED=0

log() {
  local message="$1"
  local file="$2"

  echo "[$(date)] $message" >> "$file"
}

sync_mail() {
  local last_update now seconds_since_last_update duration
  last_update="$(cat "$LAST_UPDATE_PATH")"
  now="$(date +%s)"
  log "Sync started" "$LOG_FILE"

  # Avoid pushing out-of-date email data.
  #
  # `gmi sync` runs `gmi push` then `gmi pull`. If we're out of date, we may push
  # out-of-date data (for example: move archived emails back into the inbox).
  seconds_since_last_update=$((now - last_update))
  cd "$MAIL_DIR_PATH"
  log "$seconds_since_last_update seconds since last update" "$LOG_FILE"
  if (( seconds_since_last_update > 600 )); then
    log "Pull: Begin" "$LOG_FILE"
    gmi pull >> "$LOG_FILE" 2>&1
    log "Pull: Complete" "$LOG_FILE"
  else
    log "Sync: Begin" "$LOG_FILE"
    gmi sync >> "$LOG_FILE" 2>&1
    log "Sync: Complete" "$LOG_FILE"
  fi

  date +%s > "$LAST_UPDATE_PATH"

  duration=$SECONDS
  log "Ran for $((duration / 60))min $((duration % 60))sec" "$LOG_FILE"
}

exit_check() {
  local rc=$?
  if (( LOCK_ACQUIRED == 1 )); then
    rmdir "$LOCK_DIR" 2>/dev/null || true
  fi
  if (( rc != 0 )) && command -v notify-send >/dev/null 2>&1; then
    notify-send "Error syncing email (${MAIL_DIR_NAME})."
  fi
  return "$rc"
}

trap exit_check EXIT

if [ ! -f "$LAST_UPDATE_PATH" ]; then
  log "Last update path ($LAST_UPDATE_PATH) missing. Creating it (forcing pull)." "$LOG_FILE"
  echo 0 > "$LAST_UPDATE_PATH"
fi

if ! mkdir "$LOCK_DIR" 2>/dev/null; then
  log "Another sync is already in progress." "$LOG_FILE"
  exit 0
fi
LOCK_ACQUIRED=1

sync_mail
