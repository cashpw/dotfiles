#!/usr/bin/env bash
set -euo pipefail

# Threshold percentage and alert cooldown (seconds)
THRESHOLD="${THRESHOLD:-90}"
COOLDOWN_SEC="${COOLDOWN_SEC:-3600}"
STATE_FILE="${XDG_RUNTIME_DIR:-/tmp}/disk-usage-alert.last"
NOTIFICATION_PORT=46441

# Query current usage percentage of the root filesystem
USAGE=$(df -P / | awk 'NR==2 {gsub("%","",$5); print $5}')
AVAIL=$(df -h -P / | awk 'NR==2 {print $4}')
TOTAL=$(df -h -P / | awk 'NR==2 {print $2}')
HOSTNAME=$(hostname)

if [ "$USAGE" -ge "$THRESHOLD" ]; then
  NOW=$(date +%s)
  if [ -f "$STATE_FILE" ]; then
    LAST=$(cat "$STATE_FILE" 2>/dev/null || echo 0)
    if [ $((NOW - LAST)) -lt "$COOLDOWN_SEC" ]; then
      exit 0
    fi
  fi
  printf '%s\n' "$NOW" > "$STATE_FILE"

  ALERT_MSG="[DISK ALERT] ${HOSTNAME}: Disk usage is at ${USAGE}% (${AVAIL} free of ${TOTAL})"

  # 1. Primary remote notification over Secure Shell (SSH) reverse tunnel
  if command -v socat >/dev/null 2>&1; then
    echo "$ALERT_MSG" | socat -T 5 - TCP:localhost:${NOTIFICATION_PORT} 2>/dev/null || true
  fi

  # 2. Desktop notification fallback
  if command -v notify-send >/dev/null 2>&1; then
    notify-send -u critical "Disk Space Warning" "$ALERT_MSG" 2>/dev/null || true
  fi

  # 3. Google notification service fallback
  if [ -x /google/bin/releases/g3n-team/notify_self ]; then
    /google/bin/releases/g3n-team/notify_self --title="Cloudtop Disk Alert" --message="$ALERT_MSG" 2>/dev/null || true
  fi
fi
