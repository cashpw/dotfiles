#!/usr/bin/env bash

HOST="${CLOUDTOP_HOST:-}"
TIMEOUT=2

if [ -z "$HOST" ]; then
  printf "󰅟 offline\n"
  exit 0
fi

# Run remote command to get memory and CPU.
# Use BatchMode to fail fast without prompting for credentials.
# Use ConnectTimeout to fail fast if offline.
if stats=$(ssh -o ConnectTimeout=$TIMEOUT -o BatchMode=yes "$HOST" "free | grep Mem | awk '{print int(\$3/\$2 * 100)}'; vmstat 1 2 | tail -n 1 | awk '{print 100 - \$15}'" 2>/dev/null) && [ -n "$stats" ]; then
  ram=$(echo "$stats" | sed -n '1p')
  cpu=$(echo "$stats" | sed -n '2p')

  printf "󰅟 RAM %s%% 󰅟 CPU %s%%\n" "$ram" "$cpu"
else
  printf "󰅟 offline\n"
fi
