#!/usr/bin/env bash
set -euo pipefail

BASEDIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "${BASEDIR}"

if [ -f scripts/identify_device/identify_device.sh ]; then
  source scripts/identify_device/identify_device.sh
fi

echo "================================================================"
echo " Running Post-Installation Setup & Environment Profile Tasks"
echo "================================================================"

echo ""
echo "[1/5] Updating Git Submodules and Hooks..."
git config core.hooksPath .githooks
git submodule sync --recursive || true
git submodule update --init --recursive || true

echo ""
echo "[2/5] Setting up Environment-Specific Configurations..."
bash scripts/config/setup_env.sh

echo ""
echo "[3/5] Setting up Platform Services..."
if [ "$(uname -s)" = "Darwin" ]; then
  echo "Detected macOS (Darwin): configuring template-rendered LaunchAgents..."
  uid="$(id -u)"
  if launchctl print "gui/${uid}" >/dev/null 2>&1; then
    shopt -s nullglob
    plist_templates=("${BASEDIR}/macos/LaunchAgents"/*.plist.template)
    shopt -u nullglob
    if [ "${#plist_templates[@]}" -gt 0 ]; then
      for tpl in "${plist_templates[@]}"; do
        base="${tpl##*/}"
        label="${base%.plist.template}"
        dst="$HOME/Library/LaunchAgents/${label}.plist"
        if [ -f "$dst" ]; then
          if ! launchctl print "gui/${uid}/${label}" >/dev/null 2>&1; then
            launchctl bootstrap "gui/${uid}" "$dst" || true
          fi
        fi
      done
    fi
  else
    echo "macOS GUI launchd domain gui/${uid} not available; skipping LaunchAgent bootstrap."
  fi
  echo "Run 'bash macos/macos-defaults.sh' to apply macOS defaults if needed."
else
  if command -v voxtype >/dev/null 2>&1; then
    echo "Voxtype is installed. Updating models..."
    voxtype setup --download --model medium.en --quiet --no-post-install || true
    voxtype setup --download --model base.en --quiet --no-post-install || true
    voxtype setup --quiet vad || true
  else
    echo "Voxtype binary not found in PATH yet. Run 'bash scripts/config/install_voxtype.sh' after installing system dependencies."
  fi

  echo ""
  echo "[4/5] Configuring Hardware-Specific Audio Workarounds..."
  if declare -f is_personal_framework13 >/dev/null && is_personal_framework13; then
    echo "Framework Laptop 13 detected. Configuring microphone..."
    if command -v pactl >/dev/null 2>&1; then
      echo "Setting sound card profile to 'HiFi (Mic1, Mic2, Speaker)'..."
      pactl set-card-profile alsa_card.pci-0000_c1_00.6 "HiFi (Mic1, Mic2, Speaker)" || true
      echo "Setting default input source to 'alsa_input.pci-0000_c1_00.6.HiFi__Mic2__source'..."
      pactl set-default-source alsa_input.pci-0000_c1_00.6.HiFi__Mic2__source || true
      echo "💡 Note: The Framework 13 supports a hardware-level microphone disconnect switch."
      echo "   If your microphone is still silent, ensure the side switch is showing black (black: enabled; red: disabled)."
    else
      echo "pactl not found, skipping audio configuration."
    fi
  else
    echo "No specific hardware workarounds needed for this machine."
  fi

  echo ""
  echo "[5/5] Enabling & Starting Systemd User Services..."
  if command -v systemctl >/dev/null 2>&1 && [ -n "${XDG_RUNTIME_DIR:-}" ] && [ -d "$XDG_RUNTIME_DIR" ]; then
    systemctl --user daemon-reload || true
    if command -v syncthing >/dev/null 2>&1; then
      echo "Enabling and starting syncthing.service..."
      systemctl --user enable --now syncthing.service || true
    fi
  else
    echo "systemctl user daemon not available in current shell session."
  fi
fi

echo ""
echo "[✓] Post-installation setup complete!"
