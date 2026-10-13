#!/usr/bin/env bash
set -euo pipefail

# Threshold percentage
THRESHOLD="${THRESHOLD:-90}"
NOTIFICATION_PORT=46441

# Query current usage percentage of the root filesystem
USAGE=$(df -P / | awk 'NR==2 {gsub("%","",$5); print $5}')
AVAIL=$(df -h -P / | awk 'NR==2 {print $4}')
TOTAL=$(df -h -P / | awk 'NR==2 {print $2}')
HOSTNAME=$(hostname)

if [ "$USAGE" -ge "$THRESHOLD" ]; then
  ALERT_MSG="[DISK ALERT] ${HOSTNAME}: Disk usage is at ${USAGE}% (${AVAIL} free of ${TOTAL})"

  # 1. Primary remote notification over Secure Shell (SSH) reverse tunnel
  if command -v socat >/dev/null 2>&1; then
    echo "$ALERT_MSG" | socat - TCP:localhost:${NOTIFICATION_PORT} 2>/dev/null || true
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
