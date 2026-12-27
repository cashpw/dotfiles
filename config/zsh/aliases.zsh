#!/usr/bin/env zsh

alias c="clear"

alias l="ls"
alias la="ls -a"
alias ll="ls -lah"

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

# Emacs recovery
alias emacs-unstuck='"$HOME/.scripts/utility/emacs-hang-dump.py" --recover'
alias pkemacs="pkill -i -x 'emacs(client|-nox|-[0-9].*|-arm64.*|-x86_64.*)?'"

# Systemd user TUI
alias sysu='"$HOME/.scripts/utility/systemd_user_tui.sh"'
