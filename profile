# ~/.profile: executed by the command interpreter for login shells.
# This file is not read by bash(1), if ~/.bash_profile or ~/.bash_login
# exists.

# if running bash
if [ -n "${BASH_VERSION:-}" ]; then
    # include .bashrc if it exists
    if [ -f "$HOME/.bashrc" ]; then
        . "$HOME/.bashrc"
    fi
fi

# set PATH so it includes user's private bin if it exists
if [ -d "$HOME/bin" ]; then
    PATH="$HOME/bin:$PATH"
fi

if [ -d "$HOME/.local/bin" ]; then
    PATH="$HOME/.local/bin:$PATH"
fi

if command -v dircolors >/dev/null 2>&1 && [ -f "$HOME/.config/dircolors/dircolors-solarized/dircolors.256dark" ]; then
    eval "$(dircolors "$HOME/.config/dircolors/dircolors-solarized/dircolors.256dark")"
fi

if [ -f "$HOME/is-work-laptop" ] && [ -n "${DISPLAY:-}" ] && command -v setxkbmap >/dev/null 2>&1; then
    setxkbmap -option "ctrl:swapcaps"
fi

if [ -f "$HOME/is-cloudtop" ] || [ -f "$HOME/is-work-laptop" ]; then
    [ -f "$HOME/.profile-work" ] && . "$HOME/.profile-work"
else
    [ -f "$HOME/.profile-personal" ] && . "$HOME/.profile-personal"
fi

[ -f "$HOME/.cargo/env" ] && . "$HOME/.cargo/env"
