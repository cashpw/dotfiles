#!/usr/bin/env zsh

typeset -U path PATH

for _dir in \
  "$HOME/.cargo/bin" \
  "$HOME/.local/bin" \
  "$HOME/.config/emacs/bin" \
  "$HOME/third-party/emacs-lsp-booster" \
  "$HOME/third-party/hugo" \
  "$HOME/third-party/bluetuith"; do
  [[ -d "$_dir" ]] && path=("$_dir" $path)
done

if [[ "$(uname -s)" == "Darwin" ]]; then
  # Append Apple Silicon Homebrew after system paths so Santa blocks on fresh
  # Homebrew bottles never break core OS utilities (mkdir, ls, sed, bash, git, ssh).
  # GNU utilities remain available explicitly as gls, gsed, ggrep, gawk, greadlink.
  if [[ -d /opt/homebrew/bin ]]; then
    export HOMEBREW_PREFIX="/opt/homebrew"
    export HOMEBREW_CELLAR="/opt/homebrew/Cellar"
    export HOMEBREW_REPOSITORY="/opt/homebrew"
    path+=("/opt/homebrew/bin" "/opt/homebrew/sbin")
  fi

  # Kitty CLI (kitty / kitten)
  [[ -d /Applications/kitty.app/Contents/MacOS ]] && path+=("/Applications/kitty.app/Contents/MacOS")
fi
unset _dir
