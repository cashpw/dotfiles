#!/usr/bin/env bash
set -euo pipefail

PINNED_VERSION="3.30.0"
PINNED_SHA256_64BIT="7405d6da97dc2484650a96fefad003f844ff968def2d7a816e6953f001ab4819"
PINNED_SHA256_ARM64="0ca729cfa7bf51f92033c7524a1c8ec9dfe8f6636935de0dc87d8a77ff5b0584"

FORCE=0
VERSION="$PINNED_VERSION"

usage() {
  echo "Usage: $0 [--force] [--version <X.Y.Z>]" >&2
}

while [ "$#" -gt 0 ]; do
  case "$1" in
    --force)
      FORCE=1
      shift
      ;;
    --version)
      if [ "$#" -lt 2 ]; then
        usage
        exit 2
      fi
      VERSION="${2#v}"
      shift 2
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      usage
      exit 2
      ;;
  esac
done

OS="$(uname -s)"
ARCH="$(uname -m)"
if [ "$OS" != "Linux" ]; then
  echo "Skipping Vale install (requires Linux; detected ${OS} ${ARCH})."
  exit 0
fi

case "$ARCH" in
  x86_64|amd64)
    VALE_ARCH="64-bit"
    PINNED_SHA256="$PINNED_SHA256_64BIT"
    ;;
  aarch64|arm64)
    VALE_ARCH="arm64"
    PINNED_SHA256="$PINNED_SHA256_ARM64"
    ;;
  *)
    echo "Skipping Vale install (unsupported Linux architecture: ${ARCH})." >&2
    exit 1
    ;;
esac

TARGET_DIR="$HOME/.local/bin"
TARGET_BIN="$TARGET_DIR/vale"
mkdir -p "$TARGET_DIR"

if [ "$FORCE" -ne 1 ] && [ -x "$TARGET_BIN" ]; then
  INSTALLED_VERSION="$("$TARGET_BIN" --version 2>/dev/null | awk '{print $NF}' || true)"
  if [ "$INSTALLED_VERSION" = "$VERSION" ]; then
    echo "Vale v${VERSION} is already installed at ${TARGET_BIN}."
    exit 0
  fi
fi

ARCHIVE="vale_${VERSION}_Linux_${VALE_ARCH}.tar.gz"
CHECKSUMS="vale_${VERSION}_checksums.txt"
BASE_URL="https://github.com/vale-cli/vale/releases/download/v${VERSION}"

TMP_DIR="$(mktemp -d)"
trap 'rm -rf -- "${TMP_DIR:-}"' EXIT

echo "Downloading Vale v${VERSION} (${VALE_ARCH}) from ${BASE_URL}..."
if ! curl -fsSL -o "${TMP_DIR}/${ARCHIVE}" "${BASE_URL}/${ARCHIVE}" \
  || ! curl -fsSL -o "${TMP_DIR}/${CHECKSUMS}" "${BASE_URL}/${CHECKSUMS}"; then
  echo "ERROR: Failed to download Vale v${VERSION} from GitHub." >&2
  echo "Check network access or install Vale from source." >&2
  exit 1
fi

EXPECTED_SHA256="$(awk -v file="$ARCHIVE" '$2 == file { print $1; exit }' "${TMP_DIR}/${CHECKSUMS}")"
if [ -z "$EXPECTED_SHA256" ]; then
  echo "ERROR: Could not find checksum entry for ${ARCHIVE} in ${CHECKSUMS}." >&2
  exit 1
fi

if [ "$VERSION" = "$PINNED_VERSION" ] && [ "$EXPECTED_SHA256" != "$PINNED_SHA256" ]; then
  echo "ERROR: Remote checksum for ${ARCHIVE} does not match pinned SHA256." >&2
  echo "  pinned: ${PINNED_SHA256}" >&2
  echo "  remote: ${EXPECTED_SHA256}" >&2
  exit 1
fi

ACTUAL_SHA256="$(sha256sum "${TMP_DIR}/${ARCHIVE}" | awk '{print $1}')"
if [ "$ACTUAL_SHA256" != "$EXPECTED_SHA256" ]; then
  echo "ERROR: SHA256 verification failed for ${ARCHIVE}." >&2
  echo "  expected: ${EXPECTED_SHA256}" >&2
  echo "  actual:   ${ACTUAL_SHA256}" >&2
  exit 1
fi

tar -xzf "${TMP_DIR}/${ARCHIVE}" -C "$TMP_DIR" vale
install -m 0755 "${TMP_DIR}/vale" "$TARGET_BIN"
echo "Installed $("$TARGET_BIN" --version) to ${TARGET_BIN}."
