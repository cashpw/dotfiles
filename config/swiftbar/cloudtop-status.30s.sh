#!/usr/bin/env bash
# <bitbar.title>Cloudtop & Notify Status</bitbar.title>
# <bitbar.desc>Cloudtop RAM/CPU/Disk and notification reverse-tunnel health</bitbar.desc>
# <swiftbar.hideAbout>true</swiftbar.hideAbout>
# <swiftbar.hideRunInTerminal>true</swiftbar.hideRunInTerminal>
# <swiftbar.hideLastUpdated>true</swiftbar.hideLastUpdated>
# <swiftbar.hideDisablePlugin>true</swiftbar.hideDisablePlugin>
# <swiftbar.hideSwiftBar>true</swiftbar.hideSwiftBar>

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:${PATH}"

if [[ -r "${HOME}/.config/dotfiles-local/cloudtop.env" ]]; then
  # shellcheck disable=SC1091
  source "${HOME}/.config/dotfiles-local/cloudtop.env"
fi

HOST="${CLOUDTOP_HOST:-}"
PORT="46441"
if [[ -z "$HOST" ]]; then
  echo "☁ ?"
  echo "---"
  echo "Set CLOUDTOP_HOST in ~/.config/dotfiles-local/cloudtop.env"
  exit 0
fi
URL_PORT="19876"
FONT="FiraCodeNFM-Reg"
UID_NUM=$(/usr/bin/id -u)

# 1. Check tunnel processes (ssh -N ... -R 127.0.0.1:<port>...)
TUNNEL_UP=0
if /usr/bin/pgrep -f "127.0.0.1:${PORT}:127.0.0.1:${PORT}" >/dev/null 2>&1; then
  TUNNEL_UP=1
fi

URL_TUNNEL_UP=0
if /usr/bin/pgrep -f "127.0.0.1:${URL_PORT}:127.0.0.1:${URL_PORT}" >/dev/null 2>&1; then
  URL_TUNNEL_UP=1
fi

# 2. Check local listener ports
LISTENER_UP=0
if /usr/bin/nc -z 127.0.0.1 "${PORT}" >/dev/null 2>&1; then
  LISTENER_UP=1
fi

URL_LISTENER_UP=0
if /usr/bin/nc -z 127.0.0.1 "${URL_PORT}" >/dev/null 2>&1; then
  URL_LISTENER_UP=1
fi

# 3. Query Cloudtop stats only when the shared ControlMaster connection is already open
#    (never spawn new SSH/gnubby auth attempts from the 30s menu-bar poll).
STATS=""
if /usr/local/bin/ssh -O check "$HOST" >/dev/null 2>&1; then
  STATS=$(/usr/local/bin/ssh -o ConnectTimeout=2 -o BatchMode=yes "$HOST" \
    "free | grep Mem | awk '{print int(\$3/\$2 * 100)}'; vmstat 1 2 | tail -n 1 | awk '{print 100 - \$15}'; df / | awk 'NR==2 {print int(\$3/\$2 * 100)}'" \
    2>/dev/null || true)
fi

if [ -n "$STATS" ]; then
  RAM=$(printf '%s\n' "$STATS" | /usr/bin/sed -n '1p')
  CPU=$(printf '%s\n' "$STATS" | /usr/bin/sed -n '2p')
  DISK=$(printf '%s\n' "$STATS" | /usr/bin/sed -n '3p')
  CLOUDTOP_STR="󰅟 ${RAM}%/${CPU}%/${DISK}%"
  CLOUDTOP_DETAIL="Cloudtop: RAM ${RAM}% | CPU ${CPU}% | Disk ${DISK}%"
  CLOUDTOP_COLOR="#c5c8c6"
else
  CLOUDTOP_STR="󰅟 offline"
  CLOUDTOP_DETAIL="Cloudtop: offline (or gcert expired)"
  CLOUDTOP_COLOR="#de935f"
fi

if [ "$TUNNEL_UP" -eq 1 ] && [ "$LISTENER_UP" -eq 1 ] && [ "$URL_TUNNEL_UP" -eq 1 ] && [ "$URL_LISTENER_UP" -eq 1 ]; then
  BELL="󰂚"
  BAR_COLOR="$CLOUDTOP_COLOR"
else
  BELL="󰂛"
  BAR_COLOR="#cc6666"
fi

echo "${BELL} ${CLOUDTOP_STR} | font=${FONT} size=12 color=${BAR_COLOR}"
echo "---"
echo "${CLOUDTOP_DETAIL} | font=${FONT} size=12"

# Local gMac quick stats
LOCAL_DISK=$(/bin/df -h / | /usr/bin/awk 'NR==2 {print $5 " (" $4 " free)"}')
echo "Local Disk /: ${LOCAL_DISK} | font=${FONT} size=11"

echo "---"
if [ "$LISTENER_UP" -eq 1 ]; then
  echo "Notify Listener (127.0.0.1:${PORT}): running | color=#b5bd68"
else
  echo "Notify Listener (127.0.0.1:${PORT}): stopped | color=#cc6666"
fi

if [ "$TUNNEL_UP" -eq 1 ]; then
  echo "Notify Tunnel (-> ${HOST}:${PORT}): connected | color=#b5bd68"
else
  echo "Notify Tunnel (-> ${HOST}:${PORT}): disconnected (port busy or cert expired) | color=#cc6666"
fi

if [ "$URL_LISTENER_UP" -eq 1 ]; then
  echo "URL Listener (127.0.0.1:${URL_PORT}): running | color=#b5bd68"
else
  echo "URL Listener (127.0.0.1:${URL_PORT}): stopped | color=#cc6666"
fi

if [ "$URL_TUNNEL_UP" -eq 1 ]; then
  echo "URL Tunnel (-> ${HOST}:${URL_PORT}): connected | color=#b5bd68"
else
  echo "URL Tunnel (-> ${HOST}:${URL_PORT}): disconnected (port busy or cert expired) | color=#cc6666"
fi

echo "---"
echo "Restart Notify/URL Tunnel | bash=/bin/launchctl param1=kickstart param2=-k param3=gui/${UID_NUM}/com.cashweaver.notify-tunnel terminal=false refresh=true"
echo "Restart Notify Listener | bash=/bin/launchctl param1=kickstart param2=-k param3=gui/${UID_NUM}/com.cashweaver.notify-listener terminal=false refresh=true"
echo "Restart URL Listener | bash=/bin/launchctl param1=kickstart param2=-k param3=gui/${UID_NUM}/com.cashweaver.url-listener terminal=false refresh=true"
echo "Send Local Test Notification | bash=/usr/bin/python3 param1=/Users/cashweaver/.local/bin/notify-listener.py param2=--test param3='Test notification from SwiftBar' terminal=false"
echo "View Notify Tunnel Log | bash=/usr/bin/open param1=-a param2=Console param3=/Users/cashweaver/Library/Logs/notify-tunnel.log terminal=false"
echo "View URL Listener Log | bash=/usr/bin/open param1=-a param2=Console param3=/Users/cashweaver/Library/Logs/url-listener.log terminal=false"
