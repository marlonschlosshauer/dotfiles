PS1='%D{%H:%M:%S} %~ $ '

# Fix git bricking itself because GPG wants in terminal or TTY
export GPG_TTY=$(tty)

alias tick="ping www.google.de"
alias tock="ping 8.8.8.8"
alias reload="exec zsh -l"
alias ..="cd .."
alias secret="node -e \"console.log(require('crypto').randomBytes(32).toString('base64url'))\""
alias e="emacs"

npm() {
  [[ "$1" == "u" ]] && set -- uninstall "${@:2}"
  command npm "$@"
}

pnpm() {
  [[ "$1" == "u" ]] && set -- uninstall "${@:2}"
  command pnpm "$@"
}

fpath=($HOMEBREW_PREFIX/share/zsh/site-functions $fpath)
autoload -Uz compinit
compinit
