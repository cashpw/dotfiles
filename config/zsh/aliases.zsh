#!/usr/bin/env zsh

alias c="clear"

alias l="ls"
alias la="ls --all"
alias ll="ls --all --human-readable -l"

alias ..="cd ../"
alias ..2="cd ../../"
alias ..3="cd ../../../"
alias ..4="cd ../../../../"
alias ..5="cd ../../../../../"

# Editor
alias e='emacsclient -t -a ""'
alias v='nvim'

# Applications
## Ripgrep
alias rgrep="rg"
## Zotra
#alias zotra='node ~/.local/share/zotra-server/bin/index.js'

# Emacs recovery
alias emacs-unstuck="pkill -USR2 '^emacs(-nox)?$'"

# Systemd user TUI
alias sysu='"$HOME/.scripts/utility/systemd_user_tui.sh"'
