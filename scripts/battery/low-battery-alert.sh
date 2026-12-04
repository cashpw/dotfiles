#!/bin/sh
set -eu

# Find all battery devices
for battery in /sys/class/power_supply/BAT*; do
    [ -r "$battery/capacity" ] && [ -r "$battery/status" ] || continue

    capacity=$(cat "$battery/capacity")
    status=$(cat "$battery/status")

    # Check if battery is discharging and capacity is 10% or less
    if [ "$status" = "Discharging" ] && [ "$capacity" -le 10 ]; then
        notify-send -u critical --icon=battery-caution "Low Battery" "Battery level is at ${capacity}%"
    fi
done
