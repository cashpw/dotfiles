#!/usr/bin/env bash
# Reverse SSH tunnel runner for Cloudtop -> gMac notifications (port 46441)
# and URL forwarding (port 19876).
# Managed by ~/Library/LaunchAgents/com.cashweaver.notify-tunnel.plist.

set -euo pipefail

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:${PATH}"

if [ -r "${HOME}/.config/dotfiles-local/cloudtop.env" ]; then
  # shellcheck disable=SC1091
  . "${HOME}/.config/dotfiles-local/cloudtop.env"
fi

NOTIFICATION_PORT="${NOTIFICATION_PORT:-46441}"
URL_FORWARD_PORT="${URL_FORWARD_PORT:-19876}"
REMOTE_ADDRESS="${REMOTE_ADDRESS:-${CLOUDTOP_HOST:-}}"
if [ -z "$REMOTE_ADDRESS" ]; then
  echo "REMOTE_ADDRESS/CLOUDTOP_HOST not configured; set CLOUDTOP_HOST in ~/.config/dotfiles-local/cloudtop.env" >&2
  exit 1
fi

ts() {
  /bin/date "+%Y-%m-%d %H:%M:%S"
}

if /usr/sbin/ioreg -n Root -d1 2>/dev/null | /usr/bin/grep -Eq '"CGSSessionScreenIsLocked"[[:space:]]*=[[:space:]]*Yes'; then
  echo "[$(ts)] Screen is locked; skipping tunnel reconnect."
  /bin/sleep 30
  exit 1
fi

if ! /usr/local/bin/gcertstatus >/dev/null 2>&1; then
  echo "[$(ts)] gcert expired or unavailable; waiting before retry."
  /bin/sleep 30
  exit 1
fi

echo "[$(ts)] Starting reverse tunnels 127.0.0.1:${NOTIFICATION_PORT}, 127.0.0.1:${URL_FORWARD_PORT} <- ${REMOTE_ADDRESS}"

# Dedicated non-multiplexed SSH connection using system ssh_config (-F /etc/ssh/ssh_config)
# so ~/.ssh/config LocalForward ports (8080, 8765) are not bound by the notification tunnel.
ssh_pid=""
cleanup() {
  if [ -n "$ssh_pid" ]; then
    kill "$ssh_pid" 2>/dev/null || true
    wait "$ssh_pid" 2>/dev/null || true
  fi
  exit 0
}
trap cleanup TERM INT

/usr/local/bin/ssh \
  -F /etc/ssh/ssh_config \
  -N \
  -o BatchMode=yes \
  -o ControlMaster=no \
  -o ControlPath=none \
  -o ExitOnForwardFailure=yes \
  -o ServerAliveInterval=15 \
  -o ServerAliveCountMax=3 \
  -o ConnectTimeout=10 \
  -R "127.0.0.1:${NOTIFICATION_PORT}:127.0.0.1:${NOTIFICATION_PORT}" \
  -R "127.0.0.1:${URL_FORWARD_PORT}:127.0.0.1:${URL_FORWARD_PORT}" \
  "${REMOTE_ADDRESS}" &
ssh_pid=$!

set +e
wait "$ssh_pid"
rc=$?
set -e
ssh_pid=""

echo "[$(ts)] Notification tunnel exited (code ${rc}); backing off before retry."
/bin/sleep 120
exit "$rc"
