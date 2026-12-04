#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
DOTFILES_DIR="$(cd "${SCRIPT_DIR}/../.." && pwd -P)"

safe_link() {
  local src="$1"
  local dst="$2"
  if [ -L "$dst" ]; then
    rm "$dst"
  fi
  ln -sfn "$src" "$dst"
}

# Replace legacy directory symlinks before creating real directories
if [ -L "$HOME/.config/ai" ]; then
  rm "$HOME/.config/ai"
fi
if [ -L "$HOME/.config/cosmos" ]; then
  rm "$HOME/.config/cosmos"
fi

mkdir -p "$HOME/.config/ai"
mkdir -p "$HOME/.config/cosmos"
mkdir -p "$HOME/.gemini/config"

# Linux desktop defaults (Sway, Kanshi, Voxtype)
if [ "$(uname -s)" = "Linux" ]; then
  mkdir -p "$HOME/.config/sway/config.d"
  mkdir -p "$HOME/.config/kanshi"
  mkdir -p "$HOME/.config/voxtype"

  # Clean up old autostart symlink if it exists
  rm -f "$HOME/.config/sway/config.d/autostart-env.conf"

  # Default (personal) environment symlinks
  ln -sf env-personal.conf "$HOME/.config/sway/config.d/env.conf"
  ln -sf config-personal "$HOME/.config/kanshi/config"
  ln -sf config-personal.toml "$HOME/.config/voxtype/config.toml"
fi

# AI / Gemini Prompts & Instructions (mirrored real files in dotfiles)
safe_link "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.config/ai/prompts"
safe_link "${DOTFILES_DIR}/config/cosmos/prompts" "$HOME/.config/cosmos/prompts"
safe_link "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.gemini/config/prompts"
safe_link "${DOTFILES_DIR}/gemini/GEMINI.md" "$HOME/.gemini/GEMINI.md"

# Optional machine-local overlay (overrides defaults above when installed)
if [ -x "$HOME/.config/dotfiles-local/setup_env.sh" ]; then
  "$HOME/.config/dotfiles-local/setup_env.sh"
fi
