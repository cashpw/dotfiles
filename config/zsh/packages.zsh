#!/usr/bin/env zsh

source "$HOME/.config/antigen/antigen.zsh"

antigen bundle jeffreytse/zsh-vi-mode
antigen bundle zsh-users/zsh-completions
antigen bundle zsh-users/zsh-autosuggestions
#antigen bundle zsh-users/zsh-syntax-highlighting
antigen bundle zsh-users/zsh-history-substring-search
antigen bundle MichaelAquilina/zsh-you-should-use

export NVM_DIR="$HOME/.config/nvm"
export NVM_LAZY_LOAD=true
antigen bundle lukechilds/zsh-nvm

#antigen bundle marlonrichert/zsh-edit@main

antigen apply
