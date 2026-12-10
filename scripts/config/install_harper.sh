#!/usr/bin/env bash
set -euo pipefail

PINNED_VERSION="3.4.0"
PINNED_SHA256_X86_64="0f816851a907ba30ad62af25cc4b262d6a8f3e38a85fa54c371d36b1e895dba9"
PINNED_SHA256_AARCH64="923c5b46fa915e6497b3f2d80a7b69cd601b174d0cdb6b62b60e464b4a1f7db0"

FORCE=0
VERSION="$PINNED_VERSION"
USER_SHA256=""

usage() {
  echo "Usage: $0 [--force] [--version <X.Y.Z>] [--sha256 <hex>]" >&2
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
    --sha256)
      if [ "$#" -lt 2 ]; then
        usage
        exit 2
      fi
      USER_SHA256="$(printf '%s' "${2#sha256:}" | tr '[:upper:]' '[:lower:]')"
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

if [ -z "$VERSION" ] || [[ "$VERSION" =~ [^0-9A-Za-z._+-] ]]; then
  echo "ERROR: Invalid version: ${VERSION}" >&2
  exit 2
fi

if [ -n "$USER_SHA256" ] && [[ ! "$USER_SHA256" =~ ^[0-9a-f]{64}$ ]]; then
  echo "ERROR: Invalid --sha256 value (expected 64 hex characters): ${USER_SHA256}" >&2
  exit 2
fi

OS="$(uname -s)"
ARCH="$(uname -m)"
if [ "$OS" != "Linux" ]; then
  echo "Skipping Harper install (requires Linux; detected ${OS} ${ARCH})."
  exit 0
fi

case "$ARCH" in
  x86_64|amd64)
    TARGET_TRIPLE="x86_64-unknown-linux-musl"
    PINNED_SHA256="$PINNED_SHA256_X86_64"
    ;;
  aarch64|arm64)
    TARGET_TRIPLE="aarch64-unknown-linux-musl"
    PINNED_SHA256="$PINNED_SHA256_AARCH64"
    ;;
  *)
    echo "Skipping Harper install (unsupported Linux architecture: ${ARCH})." >&2
    exit 1
    ;;
esac

TARGET_DIR="$HOME/.local/bin"
TARGET_BIN="$TARGET_DIR/harper-ls"
mkdir -p "$TARGET_DIR"

if [ "$FORCE" -ne 1 ] && [ -x "$TARGET_BIN" ]; then
  INSTALLED_VERSION="$("$TARGET_BIN" --version 2>/dev/null | awk 'NR == 1 {print $NF}' || true)"
  INSTALLED_VERSION="${INSTALLED_VERSION#v}"
  if [ "$INSTALLED_VERSION" = "$VERSION" ]; then
    echo "Harper v${VERSION} is already installed at ${TARGET_BIN}."
    exit 0
  fi
fi

ARCHIVE="harper-ls-${TARGET_TRIPLE}.tar.gz"
BASE_URL="https://github.com/Automattic/harper/releases/download/v${VERSION}"

TMP_DIR="$(mktemp -d)"
trap 'rm -rf -- "${TMP_DIR:-}"' EXIT

resolve_api_sha256() {
  local release_json="$1"
  local archive_name="$2"
  local api_url="https://api.github.com/repos/Automattic/harper/releases/tags/v${VERSION}"
  local raw_digest=""

  if ! curl -fsSL -H "Accept: application/vnd.github+json" -o "$release_json" "$api_url"; then
    echo "ERROR: Failed to fetch GitHub release metadata for Harper v${VERSION}." >&2
    echo "Pass --sha256 <hex> to specify an expected SHA256 digest explicitly." >&2
    return 1
  fi

  if command -v jq >/dev/null 2>&1; then
    raw_digest="$(jq -r --arg name "$archive_name" \
      '.assets[]? | select(.name == $name) | .digest // empty' "$release_json" | head -n 1)"
  elif command -v python3 >/dev/null 2>&1; then
    raw_digest="$(python3 - "$release_json" "$archive_name" << 'EOF'
import json
import sys

with open(sys.argv[1], "r", encoding="utf-8") as fh:
    data = json.load(fh)
target = sys.argv[2]
for asset in data.get("assets", []):
    if asset.get("name") == target:
        print(asset.get("digest") or "")
        break
EOF
)"
  else
    echo "ERROR: Need jq or python3 to read GitHub release digests for non-pinned versions." >&2
    echo "Pass --sha256 <hex> to specify an expected SHA256 digest explicitly." >&2
    return 1
  fi

  raw_digest="$(printf '%s' "${raw_digest#sha256:}" | tr '[:upper:]' '[:lower:]')"
  if [[ ! "$raw_digest" =~ ^[0-9a-f]{64}$ ]]; then
    echo "ERROR: Could not resolve a valid SHA256 digest for ${archive_name} in Harper v${VERSION}." >&2
    echo "Pass --sha256 <hex> to specify an expected SHA256 digest explicitly." >&2
    return 1
  fi

  printf '%s\n' "$raw_digest"
}

if [ -n "$USER_SHA256" ]; then
  if [ "$VERSION" = "$PINNED_VERSION" ] && [ "$USER_SHA256" != "$PINNED_SHA256" ]; then
    echo "ERROR: Provided --sha256 does not match pinned SHA256 for ${ARCHIVE}." >&2
    echo "  pinned:   ${PINNED_SHA256}" >&2
    echo "  provided: ${USER_SHA256}" >&2
    exit 1
  fi
  EXPECTED_SHA256="$USER_SHA256"
elif [ "$VERSION" = "$PINNED_VERSION" ]; then
  EXPECTED_SHA256="$PINNED_SHA256"
else
  EXPECTED_SHA256="$(resolve_api_sha256 "${TMP_DIR}/release.json" "$ARCHIVE")"
fi

echo "Downloading Harper v${VERSION} (${TARGET_TRIPLE}) from ${BASE_URL}..."
if ! curl -fsSL -o "${TMP_DIR}/${ARCHIVE}" "${BASE_URL}/${ARCHIVE}"; then
  echo "ERROR: Failed to download Harper v${VERSION} from GitHub." >&2
  echo "Check network access or install harper-ls with cargo." >&2
  exit 1
fi

ACTUAL_SHA256="$(sha256sum "${TMP_DIR}/${ARCHIVE}" | awk '{print $1}')"
if [ "$ACTUAL_SHA256" != "$EXPECTED_SHA256" ]; then
  echo "ERROR: SHA256 verification failed for ${ARCHIVE}." >&2
  echo "  expected: ${EXPECTED_SHA256}" >&2
  echo "  actual:   ${ACTUAL_SHA256}" >&2
  exit 1
fi

tar -xzf "${TMP_DIR}/${ARCHIVE}" -C "$TMP_DIR" harper-ls
install -m 0755 "${TMP_DIR}/harper-ls" "$TARGET_BIN"
echo "Installed $("$TARGET_BIN" --version) to ${TARGET_BIN}."
