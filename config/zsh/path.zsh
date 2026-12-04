#!/usr/bin/env zsh

typeset -U path PATH

for _dir in \
  "$HOME/.cargo/bin" \
  "$HOME/.local/bin" \
  "$HOME/.config/emacs/bin" \
  "$HOME/third-party/hugo" \
  "$HOME/third-party/bluetuith" \
  "$HOME/third-party/emacs-lsp-booster" \
  "/opt/homebrew/sbin" \
  "/opt/homebrew/bin"; do
  [[ -d "$_dir" ]] && path=("$_dir" $path)
done
unset _dir
