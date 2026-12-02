#!/usr/bin/env bash
set -euo pipefail

SCRIPT_PATH="$(readlink -f "${BASH_SOURCE[0]}")"
SCRIPT_DIR="$(dirname "$SCRIPT_PATH")"
DOTFILES_DIR="$(cd "${SCRIPT_DIR}/../.." && pwd -P)"

# Ensure directories exist
if [ -L "$HOME/.config/ai" ]; then
  rm "$HOME/.config/ai"
fi
mkdir -p "$HOME/.config/ai"
mkdir -p "$HOME/.config/cosmos"
mkdir -p "$HOME/.gemini/config"
mkdir -p "$HOME/.config/sway/config.d"
mkdir -p "$HOME/.config/kanshi"
mkdir -p "$HOME/.config/voxtype"

# Clean up old autostart symlink if it exists
rm -f "$HOME/.config/sway/config.d/autostart-env.conf"

# Default (personal) environment symlinks
ln -sf env-personal.conf "$HOME/.config/sway/config.d/env.conf"
ln -sf config-personal "$HOME/.config/kanshi/config"
ln -sf config-personal.toml "$HOME/.config/voxtype/config.toml"

# AI / Gemini Prompts & Instructions (mirrored real files in dotfiles)
ln -sfnT "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.config/ai/prompts"
ln -sfnT "${DOTFILES_DIR}/config/cosmos/prompts" "$HOME/.config/cosmos/prompts"
ln -sfnT "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.gemini/config/prompts"
ln -sfnT "${DOTFILES_DIR}/gemini/GEMINI.md" "$HOME/.gemini/GEMINI.md"

# Optional machine-local overlay (overrides defaults above when installed)
if [ -x "$HOME/.config/dotfiles-local/setup_env.sh" ]; then
  "$HOME/.config/dotfiles-local/setup_env.sh"
fi
