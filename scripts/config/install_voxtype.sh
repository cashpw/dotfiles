#!/usr/bin/env bash
set -euo pipefail

FORCE=0
DOWNLOAD_MODELS="${VOXTYPE_DOWNLOAD_MODELS:-0}"
for arg in "$@"; do
    case "$arg" in
        --force) FORCE=1 ;;
        --with-models) DOWNLOAD_MODELS=1 ;;
        *) echo "Usage: $0 [--force] [--with-models]" >&2; exit 2 ;;
    esac
done

# Skip gracefully on non-Linux, non-x86_64, or headless hosts unless forced.
OS=$(uname -s)
ARCH=$(uname -m)
if [ "$OS" != "Linux" ] || [ "$ARCH" != "x86_64" ]; then
    echo "Skipping Voxtype install (requires Linux x86_64; detected ${OS} ${ARCH})."
    exit 0
fi

if [ "$FORCE" -ne 1 ] && [ -z "${WAYLAND_DISPLAY:-}${DISPLAY:-}" ]; then
    echo "Skipping Voxtype install on headless host (pass --force to override)."
    exit 0
fi

VARIANT="onnx-avx2"
if [ -r /proc/cpuinfo ]; then
    if grep -q avx512f /proc/cpuinfo; then
        VARIANT="onnx-avx512"
    elif ! grep -q avx2 /proc/cpuinfo; then
        echo "WARNING: CPU does not support AVX2. Voxtype binary may crash."
    fi
fi

# Input group check (required for Vox internal hotkeys)
if ! groups | grep -q "\binput\b"; then
    echo "WARNING: You are not in the 'input' group. Voxtype's internal hotkeys will not work."
    echo "Please run: sudo usermod -aG input \$USER"
    echo "And then log out and log back in."
fi

TARGET_DIR="$HOME/.local/bin"
TARGET_BIN="$TARGET_DIR/voxtype"

mkdir -p "$TARGET_DIR"

if [ ! -f "$TARGET_BIN" ] || [ "$FORCE" -eq 1 ]; then
    echo "Searching for latest stable Voxtype Linux ${VARIANT} binary..."
    DOWNLOAD_URL=$(curl -fsSL https://api.github.com/repos/peteonrails/voxtype/releases/latest | \
      grep -o "https://github.com/peteonrails/voxtype/releases/download/[^\"]*linux-x86_64-${VARIANT}" | \
      head -n 1 || true)

    if [ -z "$DOWNLOAD_URL" ]; then
        VERSION="1.0.0"
        echo "Failed to find a suitable release dynamically. Falling back to v${VERSION}."
        DOWNLOAD_URL="https://github.com/peteonrails/voxtype/releases/download/v${VERSION}/voxtype-${VERSION}-linux-x86_64-${VARIANT}"
    fi

    echo "Downloading Voxtype from: $DOWNLOAD_URL"
    curl -fsSL -o "$TARGET_BIN" "$DOWNLOAD_URL"
    chmod +x "$TARGET_BIN"
    echo "Voxtype installed to $TARGET_BIN"
else
    echo "Voxtype is already installed."
fi

if [ "$DOWNLOAD_MODELS" -eq 1 ]; then
    echo "Checking/Downloading VoxType models..."
    "$TARGET_BIN" setup --download --model parakeet-tdt-0.6b-v3-int8 --quiet --no-post-install
    "$TARGET_BIN" setup --quiet vad
    echo "VoxType models setup complete."
else
    echo "Skipping model download (re-run with --with-models to fetch)."
fi
