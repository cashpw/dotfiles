#!/usr/bin/env zsh

# Lazy-load NVM before sourcing lukechilds/zsh-nvm
export NVM_DIR="$HOME/.config/nvm"
export NVM_LAZY_LOAD=true

# Locate antidote (Homebrew on macOS or git clone at ~/.antidote)
_antidote_zsh=""
for _candidate in \
  "${HOME}/.antidote/antidote.zsh" \
  "/opt/homebrew/opt/antidote/share/antidote/antidote.zsh" \
  "/usr/local/opt/antidote/share/antidote/antidote.zsh"; do
  if [[ -r "$_candidate" ]]; then
    _antidote_zsh="$_candidate"
    break
  fi
done

if [[ -z "$_antidote_zsh" ]] && (( $+commands[git] )); then
  git clone --depth=1 https://github.com/mattmc3/antidote.git "${HOME}/.antidote" >/dev/null 2>&1 \
    && _antidote_zsh="${HOME}/.antidote/antidote.zsh"
fi

if [[ -n "$_antidote_zsh" ]]; then
  _zsh_plugins_txt="${HOME}/.config/zsh/plugins.txt"
  _zsh_cache_dir="${XDG_CACHE_HOME:-${HOME}/.cache}/zsh"
  _zsh_plugins_static="${_zsh_cache_dir}/plugins.zsh"
  mkdir -p "$_zsh_cache_dir"

  if [[ ! -f "$_zsh_plugins_static" || "$_zsh_plugins_txt" -nt "$_zsh_plugins_static" ]]; then
    source "$_antidote_zsh"
    antidote bundle <"$_zsh_plugins_txt" >|"$_zsh_plugins_static"
  fi
  source "$_zsh_plugins_static"
  unset _zsh_plugins_txt _zsh_cache_dir _zsh_plugins_static
fi
unset _antidote_zsh _candidate
