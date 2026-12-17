#!/usr/bin/env bash
# Connect to a Cloudtop shpool session with optional jjd CitC directory setup
# and automatic reconnection.
#
# Usage:
#   shpool-cloudtop.sh                         # Interactive fzf picker over disconnected sessions
#   shpool-cloudtop.sh <session>               # Attach/create <session> via rw --shpool
#   shpool-cloudtop.sh <session> dir:<client>  # Ensure CitC client via `jj piper jjd -f` & attach

set -u

export PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:/opt/homebrew/bin:/opt/homebrew/sbin:${HOME}/.local/bin:${PATH}"

if [ -r "${HOME}/.config/dotfiles-local/cloudtop.env" ]; then
  # shellcheck disable=SC1091
  . "${HOME}/.config/dotfiles-local/cloudtop.env"
fi

REMOTE_HOST="${CLOUDTOP_HOST:?Set CLOUDTOP_HOST in ~/.config/dotfiles-local/cloudtop.env or ~/.config/zsh-work.zsh}"
CACHE_FILE="${XDG_CACHE_HOME:-$HOME/.cache}/shpool-sessions.txt"
CACHE_FILE="${CACHE_FILE/#\~/$HOME}"
CACHE_DIR="$(dirname "$CACHE_FILE")"
mkdir -p "$CACHE_DIR"

SAFE_HOST="${REMOTE_HOST//[^A-Za-z0-9._-]/_}"
RECONNECT_LOCK_FILE="${SHPOOL_RECONNECT_LOCK_FILE:-${CACHE_DIR}/reconnect-${SAFE_HOST}.lock}"
RECONNECT_COOLDOWN_FILE="${SHPOOL_RECONNECT_COOLDOWN_FILE:-${CACHE_DIR}/reconnect-${SAFE_HOST}.last_attempt}"
AUTO_RETRY_COOLDOWN="${SHPOOL_AUTO_RETRY_COOLDOWN:-60}"

SSH_BIN="${SHPOOL_SSH_BIN:-/usr/local/bin/ssh}"
GCERT_BIN="${SHPOOL_GCERT_BIN:-/usr/local/bin/gcert}"
GCERTSTATUS_BIN="${SHPOOL_GCERTSTATUS_BIN:-/usr/local/bin/gcertstatus}"

resolve_probe_endpoint() {
  local cfg relay_host host port
  cfg=$(/usr/bin/ssh -G "$REMOTE_HOST" 2>/dev/null || true)
  relay_host=$(printf '%s\n' "$cfg" \
    | /usr/bin/awk '/^proxycommand / { for (i=1; i<=NF; i++) if ($i ~ /^-relay=/) { sub(/^-relay=/, "", $i); print $i; exit } }')
  if [ -n "$relay_host" ]; then
    SHPOOL_PROBE_HOST="$relay_host"
    SHPOOL_PROBE_PORT="${SHPOOL_PROBE_PORT:-443}"
  else
    host=$(printf '%s\n' "$cfg" | /usr/bin/awk '/^hostname / {print $2; exit}')
    port=$(printf '%s\n' "$cfg" | /usr/bin/awk '/^port / {print $2; exit}')
    SHPOOL_PROBE_HOST="${host:-$REMOTE_HOST}"
    SHPOOL_PROBE_PORT="${SHPOOL_PROBE_PORT:-${port:-22}}"
  fi
}

if [ -z "${SHPOOL_PROBE_HOST:-}" ]; then
  resolve_probe_endpoint
fi
SHPOOL_PROBE_PORT="${SHPOOL_PROBE_PORT:-443}"

export FZF_DEFAULT_OPTS="--color=bg+:#373b41,bg:#1d1f21,spinner:#8abeb7,hl:#81a2be,fg:#c5c8c6,header:#969896,info:#f0c674,pointer:#81a2be,marker:#b5bd68,fg+:#ffffff,prompt:#81a2be,hl+:#81a2be --border=none --layout=reverse --height=100% --info=inline"

refresh_cache_bg() {
  (
    "$SSH_BIN" -O check "$REMOTE_HOST" >/dev/null 2>&1 || exit 0
    local sessions
    if sessions=$("$SSH_BIN" -o BatchMode=yes -o ConnectTimeout=5 "$REMOTE_HOST" 'export PATH="$HOME/.local/bin:$PATH"; shpool list' 2>/dev/null); then
      printf '%s\n' "$sessions" \
        | /usr/bin/awk 'NR>1 && $NF=="disconnected" {print $1}' \
        > "${CACHE_FILE}.tmp.$$" \
        && /bin/mv -f "${CACHE_FILE}.tmp.$$" "$CACHE_FILE"
    fi
  ) &
}

pick_session() {
  [ -f "$CACHE_FILE" ] || /usr/bin/touch "$CACHE_FILE"

  if command -v fzf >/dev/null 2>&1; then
    local fzf_out query key selection
    fzf_out=$(fzf --print-query --expect=alt-enter \
                  --prompt="shpool > " \
                  --header="[Enter] select/create  [Alt-Enter] use exact query" \
                  < "$CACHE_FILE" || true)
    query=$(printf '%s\n' "$fzf_out" | /usr/bin/sed -n '1p')
    key=$(printf '%s\n' "$fzf_out" | /usr/bin/sed -n '2p')
    selection=$(printf '%s\n' "$fzf_out" | /usr/bin/sed -n '3p')

    if [ "$key" = "alt-enter" ]; then
      printf '%s\n' "$query"
    else
      printf '%s\n' "${selection:-$query}"
    fi
  else
    echo "Known disconnected sessions:" >&2
    /bin/cat "$CACHE_FILE" >&2
    local name=""
    read -r -p "Shpool session (new or disconnected): " name
    printf '%s\n' "$name"
  fi
}

SESSION_NAME="${1:-}"
MODE="${2:-}"
WINDOW_TITLE="${3:-$SESSION_NAME}"

if [ -z "$SESSION_NAME" ]; then
  refresh_cache_bg
  SESSION_NAME=$(pick_session)
  [ -n "$SESSION_NAME" ] || exit 0
  WINDOW_TITLE="$SESSION_NAME"
fi

# Normalize bare 5+ digit bug IDs to b<id> so jj piper jjd treats them as CitC
# client names rather than CL numbers.
if [[ "$MODE" == dir:* ]]; then
  RAW_WS="${MODE#dir:}"
  if [[ "$RAW_WS" =~ ^[0-9]{5,}$ ]]; then
    MODE="dir:b${RAW_WS}"
    if [[ "$SESSION_NAME" == "$RAW_WS" ]]; then
      SESSION_NAME="b${RAW_WS}"
    fi
  fi
fi

# Remove from disconnected cache immediately while attached
if [ -f "$CACHE_FILE" ]; then
  /usr/bin/grep -vFx "$SESSION_NAME" "$CACHE_FILE" > "${CACHE_FILE}.tmp.$$" 2>/dev/null || true
  /bin/mv -f "${CACHE_FILE}.tmp.$$" "$CACHE_FILE"
fi

# Set terminal window title so AeroSpace/SwiftBar reflect the session / bug title
printf '\033]0;%s\007' "$WINDOW_TITLE"

add_back_to_cache() {
  if ! /usr/bin/grep -qxF "$SESSION_NAME" "$CACHE_FILE" 2>/dev/null; then
    printf '%s\n' "$SESSION_NAME" >> "$CACHE_FILE"
  fi
}

SESSION_Q=$(printf '%q' "$SESSION_NAME")

if [[ "$MODE" == dir:* ]]; then
  WORKSPACE="${MODE#dir:}"
  WORKSPACE_Q=$(printf '%q' "$WORKSPACE")
  CONNECT_DESC="shpool '${SESSION_NAME}' (jjd: ${WORKSPACE})"

  REMOTE_CMD="export PATH=\"\$HOME/.local/bin:\$PATH\"; \
SESSION=${SESSION_Q}; WORKSPACE=${WORKSPACE_Q}; \
if shpool list 2>/dev/null | awk 'NR>1 {print \$1}' | grep -Fxq \"\$SESSION\"; then \
  exec shpool attach -f \"\$SESSION\"; \
fi; \
DIR=\$(jj piper jjd -f \"\$WORKSPACE\" | tail -n 1); \
if [ -n \"\$DIR\" ] && [ -d \"\$DIR\" ]; then \
  printf 'Starting shpool session %s in %s\n' \"\$SESSION\" \"\$DIR\"; \
  exec shpool attach -f -d \"\$DIR\" \"\$SESSION\"; \
else \
  printf 'Warning: jjd could not resolve %s; starting shpool session %s in \$HOME\n' \"\$WORKSPACE\" \"\$SESSION\" >&2; \
  exec shpool attach -f \"\$SESSION\"; \
fi"
else
  CONNECT_DESC="shpool '${SESSION_NAME}'"
  REMOTE_CMD="export PATH=\"\$HOME/.local/bin:\$PATH\"; exec shpool attach -f ${SESSION_Q}"
fi

screen_is_locked() {
  if [ -n "${SHPOOL_SCREEN_LOCKED:-}" ]; then
    [ "$SHPOOL_SCREEN_LOCKED" = "1" ]
    return $?
  fi
  /usr/sbin/ioreg -n Root -d1 2>/dev/null \
    | /usr/bin/grep -Eq '"CGSSessionScreenIsLocked"[[:space:]]*=[[:space:]]*Yes'
}

network_reachable() {
  /usr/bin/nc -z -G 2 "$SHPOOL_PROBE_HOST" "$SHPOOL_PROBE_PORT" >/dev/null 2>&1
}

control_master_ready() {
  if "$GCERTSTATUS_BIN" >/dev/null 2>&1 \
     && "$SSH_BIN" -O check "$REMOTE_HOST" >/dev/null 2>&1; then
    /bin/rm -f "$RECONNECT_COOLDOWN_FILE"
    return 0
  fi
  return 1
}

try_open_control_master() {
  # Run under a non-blocking advisory lock so only one waiting window
  # establishes the shared ControlMaster (and triggers one FIDO2 touch prompt).
  (
    /usr/bin/lockf -s -t 0 9 || exit 75

    if control_master_ready; then
      exit 0
    fi

    local now last_try rc
    now=$(/bin/date +%s)
    if [ -f "$RECONNECT_COOLDOWN_FILE" ]; then
      last_try=$(/bin/cat "$RECONNECT_COOLDOWN_FILE" 2>/dev/null || true)
      if [[ "$last_try" =~ ^[0-9]+$ ]] \
         && [ $((now - last_try)) -lt "$AUTO_RETRY_COOLDOWN" ]; then
        exit 76
      fi
    fi

    echo "Network is back; opening shared SSH connection (tap security key if prompted)..."
    if "$SSH_BIN" -o ConnectTimeout=15 "$REMOTE_HOST" true </dev/null; then
      /bin/rm -f "$RECONNECT_COOLDOWN_FILE"
      exit 0
    else
      rc=$?
      /bin/date +%s > "$RECONNECT_COOLDOWN_FILE"
      echo "Auto-reconnect failed (exit $rc); next auto-attempt in ${AUTO_RETRY_COOLDOWN}s (or press Enter now)."
      exit 1
    fi
  ) 9>>"$RECONNECT_LOCK_FILE"
}

wait_for_reconnect() {
  local rc="$1"
  local poll_secs="${SHPOOL_RECONNECT_POLL_SECS:-2}"
  local notified_gcert=0
  echo "Disconnected (exit $rc)."
  /bin/sleep "$poll_secs"

  if control_master_ready; then
    return 0
  fi

  # Avoid gnubby/SSH spam while asleep, screen-locked, or offline; elect a single
  # leader to rebuild ControlMaster once unlocked and online, or force on Enter.
  echo "Waiting for shared SSH connection (auto-reconnecting when unlocked & online; press Enter to force, or Ctrl-C to close)..."
  while true; do
    if control_master_ready; then
      return 0
    fi

    if ! "$GCERTSTATUS_BIN" >/dev/null 2>&1; then
      if [ "$notified_gcert" -eq 0 ]; then
        echo "gcert expired; waiting for gcert (run gcert or press Enter to re-auth)..."
        notified_gcert=1
      fi
    else
      notified_gcert=0
      if ! screen_is_locked && network_reachable; then
        if try_open_control_master; then
          return 0
        fi
      fi
    fi

    if [ -t 0 ]; then
      if read -r -t "$poll_secs" _; then
        /bin/rm -f "$RECONNECT_COOLDOWN_FILE"
        if ! "$GCERTSTATUS_BIN" >/dev/null 2>&1; then
          "$GCERT_BIN" || true
        fi
        return 0
      fi
    else
      /bin/sleep "$poll_secs"
    fi
  done
}

while true; do
  if ! "$GCERTSTATUS_BIN" >/dev/null 2>&1; then
    echo "gcert expired or unavailable; running gcert..."
    "$GCERT_BIN" || true
  fi

  echo "Connecting to ${CONNECT_DESC} on ${REMOTE_HOST}..."
  "$SSH_BIN" -t "$REMOTE_HOST" "$REMOTE_CMD"
  rc=$?
  add_back_to_cache

  if [ "$rc" -eq 0 ]; then
    exit 0
  fi

  wait_for_reconnect "$rc"
done
