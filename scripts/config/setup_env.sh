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

# Replace legacy directory symlink before creating real directory
if [ -L "$HOME/.config/ai" ]; then
  rm "$HOME/.config/ai"
fi

mkdir -p "$HOME/.config/ai"
mkdir -p "$HOME/.gemini/config"

# Linux desktop profiles (Sway, Kanshi, Voxtype, i3status-rs)
if [ "$(uname -s)" = "Linux" ]; then
  mkdir -p "$HOME/.config/sway/config.d"
  mkdir -p "$HOME/.config/kanshi"
  mkdir -p "$HOME/.config/voxtype"
  mkdir -p "$HOME/.config/i3status-rs"

  # Clean up old autostart symlink if it exists
  rm -f "$HOME/.config/sway/config.d/autostart-env.conf"

  profile="personal"
  if [ -f "$HOME/.scripts/identify_device/identify_device.sh" ]; then
    # shellcheck disable=SC1091
    source "$HOME/.scripts/identify_device/identify_device.sh"
    if is_work_machine; then
      profile="work"
    fi
  elif [ -f "${SCRIPT_DIR}/../identify_device/identify_device.sh" ]; then
    # shellcheck disable=SC1091
    source "${SCRIPT_DIR}/../identify_device/identify_device.sh"
    if is_work_machine; then
      profile="work"
    fi
  fi

  if [ "$profile" = "work" ]; then
    echo "Setting up configuration for WORK environment..."
    (cd "$HOME/.config/sway/config.d" && ln -sf env-work.conf env.conf)
    (cd "$HOME/.config/kanshi" && ln -sf config-work config)
    (cd "$HOME/.config/voxtype" && ln -sf config-work.toml config.toml)
    (cd "$HOME/.config/i3status-rs" && ln -sf config-work.toml config.toml)
  else
    echo "Setting up configuration for PERSONAL environment..."
    (cd "$HOME/.config/sway/config.d" && ln -sf env-personal.conf env.conf)
    (cd "$HOME/.config/kanshi" && ln -sf config-personal config)
    (cd "$HOME/.config/voxtype" && ln -sf config-personal.toml config.toml)
    (cd "$HOME/.config/i3status-rs" && ln -sf config-personal.toml config.toml)
  fi
fi

# On non-work machines, link personal AI prompts, rules, skills, doc templates,
# and Gemini defaults without touching work-managed symlinks on work hosts.
if [ "${profile:-personal}" != "work" ]; then
  safe_link "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.config/ai/prompts"
  safe_link "${DOTFILES_DIR}/config/ai/rules" "$HOME/.config/ai/rules"
  safe_link "${DOTFILES_DIR}/config/ai/skills" "$HOME/.config/ai/skills"
  safe_link "${DOTFILES_DIR}/config/ai/doc-templates" "$HOME/.config/ai/doc-templates"
  safe_link "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.gemini/config/prompts"
  safe_link "${DOTFILES_DIR}/config/ai/rules" "$HOME/.gemini/config/rules"
  safe_link "${DOTFILES_DIR}/gemini/GEMINI.md" "$HOME/.gemini/GEMINI.md"

  mkdir -p "$HOME/.local/bin"
  safe_link "${DOTFILES_DIR}/config/ai/lint_prose/lint_prose.py" "$HOME/.local/bin/lint_prose"

  mkdir -p "$HOME/.gemini/skills"
  for skill_dir in "${DOTFILES_DIR}/config/ai/skills"/*/; do
    [ -d "$skill_dir" ] || continue
    skill_dir="${skill_dir%/}"
    safe_link "$skill_dir" "$HOME/.gemini/skills/$(basename "$skill_dir")"
  done
fi

# Optional machine-local overlay (overrides defaults above when installed)
if [ -x "$HOME/.config/dotfiles-local/setup_env.sh" ]; then
  "$HOME/.config/dotfiles-local/setup_env.sh"
fi
