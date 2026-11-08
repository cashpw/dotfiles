if [[ -f "$HOME/is-cloudtop" ]]; then
  IS_WORK_CLOUDTOP=1
  IS_WORK=1
elif [[ -f "$HOME/is-work-laptop" ]]; then
  IS_WORK_LAPTOP=1
  IS_WORK=1
else
  IS_WORK=0
fi

if [[ $IS_WORK -eq 0 ]] && (( $+commands[keychain] )); then
    local -a ssh_keys
    ssh_keys=()
    for k in cashpw cashbweaver ultracc id_ed25519 id_rsa; do
        [[ -f "$HOME/.ssh/$k" ]] && ssh_keys+=("$k")
    done
    if (( ${#ssh_keys} > 0 )); then
        eval "$(keychain --eval --quiet "${ssh_keys[@]}")"
    fi
fi

autoload -Uz compinit bashcompinit edit-command-line
compinit -C
bashcompinit
zle -N edit-command-line

function cashpw_zvm_after_init() {
  bindkey '^x^e' edit-command-line
  bindkey '^g' edit-command-line
  bindkey -M vicmd 'v' edit-command-line
  [[ -n "${terminfo[kcuu1]:-}" ]] && bindkey "$terminfo[kcuu1]" history-substring-search-up
  [[ -n "${terminfo[kcud1]:-}" ]] && bindkey "$terminfo[kcud1]" history-substring-search-down
  bindkey -M vicmd 'k' history-substring-search-up
  bindkey -M vicmd 'j' history-substring-search-down
}
zvm_after_init_commands+=(cashpw_zvm_after_init)

source "$HOME/.config/zsh/config.zsh"
source "$HOME/.config/zsh/packages.zsh"
source "$HOME/.config/zsh/path.zsh"
source "$HOME/.config/zsh/aliases.zsh"
source "$HOME/.config/zsh/environment.zsh"

if [[ $IS_WORK -eq 1 ]]; then
    [[ -f "$HOME/.config/zsh/work.zsh" ]] && source "$HOME/.config/zsh/work.zsh"
    [[ -f "$HOME/.config/zsh-work.zsh" ]] && source "$HOME/.config/zsh-work.zsh"
else
    [[ -f "$HOME/.config/zsh/personal.zsh" ]] && source "$HOME/.config/zsh/personal.zsh"
fi

alias rwc='rw -r --gmosh -S --shpool_session "tty-$(basename "$(tty)")" "${CLOUDTOP_HOST:?Set CLOUDTOP_HOST in ~/.config/zsh-work.zsh}"'

if (( $+commands[fzf] )); then
  zvm_after_init_commands+=('source <(fzf --zsh) 2>/dev/null || true')
fi

if [[ "$TERM" != "dumb" ]] && (( $+commands[starship] )); then
  zvm_after_init_commands+=('eval "$(starship init zsh)"')
fi
