#!/usr/bin/env bash
set -euo pipefail

usage() {
  printf 'Usage: %s [--list | --help]\nInteractive fzf browser for systemd --user units and timers.\n' "${0##*/}"
}

list_units() {
  local types="service,timer,mount,automount,socket,path"
  awk '
    NF == 0 || $1 ~ /@\./ { next }
    NR == FNR { file_state[$1] = $2; next }
    {
      seen[$1] = 1
      active[$1] = $3
      substate[$1] = $4
      fstate[$1] = ($1 in file_state ? file_state[$1] : "-")
    }
    END {
      w = 24; wa = 10; ws = 10
      for (u in file_state) {
        if (!(u in seen)) {
          active[u] = "-"
          substate[u] = "-"
          fstate[u] = file_state[u]
        }
      }
      for (u in active) {
        if (length(u) + 2 > w) w = length(u) + 2
        if (length(active[u]) + 2 > wa) wa = length(active[u]) + 2
        if (length(substate[u]) + 2 > ws) ws = length(substate[u]) + 2
      }
      for (u in active) {
        printf "%-*s %-*s %-*s %s\n", w, u, wa, active[u], ws, substate[u], fstate[u]
      }
    }' \
    <(systemctl --user list-unit-files --type="$types" --no-legend --no-pager) \
    <(systemctl --user list-units --type="$types" --all --plain --no-legend --no-pager) | sort
}

main() {
  case "${1:-}" in
    -h|--help) usage; exit 0 ;;
    --list)
      (( $# == 1 )) || { usage >&2; exit 2; }
      command -v systemctl >/dev/null 2>&1 || { echo "Missing required command: systemctl" >&2; exit 1; }
      list_units; exit 0 ;;
    "") ;;
    *) usage >&2; exit 2 ;;
  esac

  local cmd selection unit action rc=0
  for cmd in fzf systemctl journalctl; do
    command -v "$cmd" >/dev/null 2>&1 || { echo "Missing required command: $cmd" >&2; exit 1; }
  done

  selection="$(list_units | fzf --header='UNIT | ACTIVE | SUB | UNIT-FILE (ESC to quit)' \
    --preview='systemctl --user status {1} --no-pager -l 2>&1 || true; echo "=== Recent Logs ==="; journalctl --user -u {1} -n 40 --no-pager 2>&1 || true' \
    --preview-window='right:60%:wrap')" || exit 0
  unit="${selection%% *}"
  [[ -n "$unit" ]] || exit 0

  local -a actions=(status logs start stop restart)
  if [[ "$(systemctl --user show -p CanReload --value "$unit" 2>/dev/null || true)" == "yes" ]]; then
    actions+=(reload)
  fi

  action="$(printf '%s\n' "${actions[@]}" | \
    fzf --prompt="Action ($unit)> " --height=10 --layout=reverse)" || exit 0
  case "$action" in
    status) systemctl --user status "$unit" --no-pager || true ;;
    logs) journalctl --user -u "$unit" -n 100 --no-pager || true ;;
    start|stop|restart|reload)
      systemctl --user "$action" "$unit" || rc=$?
      if (( rc != 0 )); then
        printf 'Warning: systemctl --user %s %s failed (exit %d)\n' "$action" "$unit" "$rc" >&2
      fi
      systemctl --user status "$unit" --no-pager || true
      return "$rc"
      ;;
  esac
}

main "$@"
