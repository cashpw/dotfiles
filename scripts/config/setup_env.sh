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

# Linux desktop profiles (Sway, Kanshi, Voxtype, i3status-rs)
if [ "$(uname -s)" = "Linux" ]; then
  mkdir -p "$HOME/.config/sway/config.d"
  mkdir -p "$HOME/.config/kanshi"
  mkdir -p "$HOME/.config/voxtype"
  mkdir -p "$HOME/.config/i3status-rs"

  # Clean up old autostart symlink if it exists
  rm -f "$HOME/.config/sway/config.d/autostart-env.conf"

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

# macOS LaunchAgent templates (rendered outside dotfiles-local guard so both
# personal and work Macs get portable @HOME@-substituted plists).
if [ "$(uname -s)" = "Darwin" ]; then
  mkdir -p "$HOME/Library/LaunchAgents" "$HOME/Library/Logs"
  shopt -s nullglob
  plist_templates=("${DOTFILES_DIR}/macos/LaunchAgents"/*.plist.template)
  shopt -u nullglob
  if [ "${#plist_templates[@]}" -gt 0 ]; then
    for tpl in "${plist_templates[@]}"; do
      base="${tpl##*/}"
      dst="$HOME/Library/LaunchAgents/${base%.template}"
      tmp="$(mktemp "$HOME/Library/LaunchAgents/.${base%.template}.XXXXXX")"
      while IFS= read -r line || [ -n "$line" ]; do
        printf '%s\n' "${line//@HOME@/$HOME}"
      done < "$tpl" > "$tmp"
      if ! /usr/bin/plutil -lint "$tmp" >/dev/null; then
        rm -f "$tmp"
        echo "Rendered LaunchAgent plist failed plutil -lint: $tpl" >&2
        exit 1
      fi
      chmod 0644 "$tmp"
      if [ -f "$dst" ] && cmp -s "$tmp" "$dst"; then
        rm -f "$tmp"
      else
        mv -f "$tmp" "$dst"
      fi
    done
  fi
fi

# Link personal AI prompts, rules, skills, doc templates, and Gemini/Jetski
# defaults whenever no machine-local work overlay manages them (covers both
# personal hosts and work laptops without a local Piper overlay).
if [ ! -x "$HOME/.config/dotfiles-local/setup_env.sh" ]; then
  safe_link "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.config/ai/prompts"
  safe_link "${DOTFILES_DIR}/config/ai/rules" "$HOME/.config/ai/rules"
  safe_link "${DOTFILES_DIR}/config/ai/skills" "$HOME/.config/ai/skills"
  safe_link "${DOTFILES_DIR}/config/ai/doc-templates" "$HOME/.config/ai/doc-templates"
  safe_link "${DOTFILES_DIR}/config/ai/prompts" "$HOME/.gemini/config/prompts"
  if [ -L "$HOME/.gemini/config/rules" ]; then
    rm "$HOME/.gemini/config/rules"
  fi
  safe_link "${DOTFILES_DIR}/gemini/rules.json" "$HOME/.gemini/config/rules.json"
  safe_link "${DOTFILES_DIR}/gemini/skills.json" "$HOME/.gemini/config/skills.json"
  safe_link "${DOTFILES_DIR}/gemini/GEMINI.md" "$HOME/.gemini/config/GEMINI.md"
  safe_link "${DOTFILES_DIR}/gemini/GEMINI.md" "$HOME/.gemini/GEMINI.md"

  mkdir -p "$HOME/.gemini/jetski"
  safe_link "${DOTFILES_DIR}/config/ai/skills" "$HOME/.gemini/jetski/skills"

  mkdir -p "$HOME/.local/bin"
  safe_link "${DOTFILES_DIR}/config/ai/lint_prose/lint_prose.py" "$HOME/.local/bin/lint_prose"

  mkdir -p "$HOME/.gemini/skills"
  for link in "$HOME/.gemini/skills"/*; do
    [ -L "$link" ] || continue
    target="$(readlink "$link" 2>/dev/null || true)"
    case "$target" in
      "${DOTFILES_DIR}/config/ai/skills/"*)
        [ -e "$link" ] || rm -- "$link"
        ;;
    esac
  done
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
