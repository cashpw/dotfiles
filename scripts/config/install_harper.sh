#!/usr/bin/env bash
set -euo pipefail

PINNED_VERSION="3.4.0"
PINNED_LS_SHA256_X86_64="0f816851a907ba30ad62af25cc4b262d6a8f3e38a85fa54c371d36b1e895dba9"
PINNED_LS_SHA256_AARCH64="923c5b46fa915e6497b3f2d80a7b69cd601b174d0cdb6b62b60e464b4a1f7db0"
PINNED_CLI_SHA256_X86_64="efb4c3c532fd974bd7332f148eea0dabd7ff2239b7bfc9d6d65d20740cfbb605"
PINNED_CLI_SHA256_AARCH64="a9737811534bcc8630b6817db1703e69d86ed1801e853f30e7621d7f179ca4fc"

FORCE=0
VERSION="$PINNED_VERSION"
USER_LS_SHA256=""
USER_CLI_SHA256=""

usage() {
  echo "Usage: $0 [--force] [--version <X.Y.Z>] [--sha256 <hex>] [--cli-sha256 <hex>]" >&2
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
      USER_LS_SHA256="$(printf '%s' "${2#sha256:}" | tr '[:upper:]' '[:lower:]')"
      shift 2
      ;;
    --cli-sha256)
      if [ "$#" -lt 2 ]; then
        usage
        exit 2
      fi
      USER_CLI_SHA256="$(printf '%s' "${2#sha256:}" | tr '[:upper:]' '[:lower:]')"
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

if [ -n "$USER_LS_SHA256" ] && [[ ! "$USER_LS_SHA256" =~ ^[0-9a-f]{64}$ ]]; then
  echo "ERROR: Invalid --sha256 value (expected 64 hex characters): ${USER_LS_SHA256}" >&2
  exit 2
fi

if [ -n "$USER_CLI_SHA256" ] && [[ ! "$USER_CLI_SHA256" =~ ^[0-9a-f]{64}$ ]]; then
  echo "ERROR: Invalid --cli-sha256 value (expected 64 hex characters): ${USER_CLI_SHA256}" >&2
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
    PINNED_LS_SHA256="$PINNED_LS_SHA256_X86_64"
    PINNED_CLI_SHA256="$PINNED_CLI_SHA256_X86_64"
    ;;
  aarch64|arm64)
    TARGET_TRIPLE="aarch64-unknown-linux-musl"
    PINNED_LS_SHA256="$PINNED_LS_SHA256_AARCH64"
    PINNED_CLI_SHA256="$PINNED_CLI_SHA256_AARCH64"
    ;;
  *)
    echo "Skipping Harper install (unsupported Linux architecture: ${ARCH})." >&2
    exit 1
    ;;
esac

TARGET_DIR="$HOME/.local/bin"
mkdir -p "$TARGET_DIR"

BASE_URL="https://github.com/Automattic/harper/releases/download/v${VERSION}"
TMP_DIR=""
cleanup() {
  if [ -n "${TMP_DIR:-}" ]; then
    rm -rf -- "$TMP_DIR"
  fi
}
trap cleanup EXIT

resolve_api_sha256() {
  local release_json="$1"
  local archive_name="$2"
  local sha_flag="$3"
  local api_url="https://api.github.com/repos/Automattic/harper/releases/tags/v${VERSION}"
  local raw_digest=""

  if [ ! -f "$release_json" ]; then
    if ! curl -fsSL -H "Accept: application/vnd.github+json" -o "$release_json" "$api_url"; then
      echo "ERROR: Failed to fetch GitHub release metadata for Harper v${VERSION}." >&2
      echo "Pass ${sha_flag} <hex> to specify an expected SHA256 digest explicitly." >&2
      return 1
    fi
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
    echo "Pass ${sha_flag} <hex> to specify an expected SHA256 digest explicitly." >&2
    return 1
  fi

  raw_digest="$(printf '%s' "${raw_digest#sha256:}" | tr '[:upper:]' '[:lower:]')"
  if [[ ! "$raw_digest" =~ ^[0-9a-f]{64}$ ]]; then
    echo "ERROR: Could not resolve a valid SHA256 digest for ${archive_name} in Harper v${VERSION}." >&2
    echo "Pass ${sha_flag} <hex> to specify an expected SHA256 digest explicitly." >&2
    return 1
  fi

  printf '%s\n' "$raw_digest"
}

install_binary() {
  local bin_name="$1"
  local pinned_sha256="$2"
  local user_sha256="$3"
  local sha_flag="$4"
  local target_bin="${TARGET_DIR}/${bin_name}"
  local installed_version=""
  local archive="${bin_name}-${TARGET_TRIPLE}.tar.gz"
  local expected_sha256=""
  local actual_sha256=""
  local installed_output=""

  if [ "$FORCE" -ne 1 ] && [ -x "$target_bin" ]; then
    installed_version="$("$target_bin" --version 2>/dev/null | awk 'NR == 1 {print $NF}' || true)"
    installed_version="${installed_version#v}"
    if [ "$installed_version" = "$VERSION" ]; then
      echo "${bin_name} v${VERSION} is already installed at ${target_bin}."
      return 0
    fi
  fi

  if [ -z "$TMP_DIR" ]; then
    TMP_DIR="$(mktemp -d)"
  fi

  if [ -n "$user_sha256" ]; then
    if [ "$VERSION" = "$PINNED_VERSION" ] && [ "$user_sha256" != "$pinned_sha256" ]; then
      echo "ERROR: Provided ${sha_flag} does not match pinned SHA256 for ${archive}." >&2
      echo "  pinned:   ${pinned_sha256}" >&2
      echo "  provided: ${user_sha256}" >&2
      return 1
    fi
    expected_sha256="$user_sha256"
  elif [ "$VERSION" = "$PINNED_VERSION" ]; then
    expected_sha256="$pinned_sha256"
  else
    if ! expected_sha256="$(resolve_api_sha256 "${TMP_DIR}/release.json" "$archive" "$sha_flag")"; then
      return 1
    fi
  fi

  echo "Downloading ${bin_name} v${VERSION} (${TARGET_TRIPLE}) from ${BASE_URL}..."
  if ! curl -fsSL -o "${TMP_DIR}/${archive}" "${BASE_URL}/${archive}"; then
    echo "ERROR: Failed to download ${bin_name} v${VERSION} from GitHub." >&2
    echo "Check network access or install ${bin_name} with cargo." >&2
    return 1
  fi

  actual_sha256="$(sha256sum "${TMP_DIR}/${archive}" | awk '{print $1}')"
  if [ "$actual_sha256" != "$expected_sha256" ]; then
    echo "ERROR: SHA256 verification failed for ${archive}." >&2
    echo "  expected: ${expected_sha256}" >&2
    echo "  actual:   ${actual_sha256}" >&2
    return 1
  fi

  tar -xzf "${TMP_DIR}/${archive}" -C "$TMP_DIR" "$bin_name"
  install -m 0755 "${TMP_DIR}/${bin_name}" "$target_bin"
  installed_output="$("$target_bin" --version)"
  echo "Installed ${installed_output} to ${target_bin}."
}

install_binary "harper-ls" "$PINNED_LS_SHA256" "$USER_LS_SHA256" "--sha256"
install_binary "harper-cli" "$PINNED_CLI_SHA256" "$USER_CLI_SHA256" "--cli-sha256"
