# Change prompt
PS1='%D{%H:%M:%S} %~ $ '

# Set region
export LC_ALL=en_US.UTF-8
export LANG=en_US.UTF-8

# Import aliases
if [ -f ~/.alias ]; then
    . ~/.alias
fi

npm() {
  if [[ "$1" == "u" ]]; then
    shift
    command npm uninstall "$@"
  else
    command npm "$@"
  fi
}

pnpm() {
  if [[ "$1" == "u" ]]; then
    shift
    command pnpm uninstall "$@"
  else
    command pnpm "$@"
  fi
}

export PATH="/opt/homebrew/opt/node@16/bin:/opt/homebrew/lib/node_modules/typescript/lib:$PATH"

if type brew &>/dev/null; then
    FPATH="$(brew --prefix)/share/zsh/site-functions:${FPATH}"
fi
autoload -Uz compinit
compinit

# Fix git bricking itself because GPG wants in terminal or TTY
export GPG_TTY=$(tty)

# bun completions
[ -s "/Users/msc/.bun/_bun" ] && source "/Users/msc/.bun/_bun"

# bun
export BUN_INSTALL="$HOME/.bun"
export PATH="$BUN_INSTALL/bin:$PATH"
export PATH="/opt/homebrew/opt/openjdk/bin:$PATH"
export PATH="$HOME/.local/bin:$PATH"

# pnpm
export PNPM_HOME="/Users/msc/Library/pnpm"
case ":$PATH:" in
  *":$PNPM_HOME/bin:"*) ;;
  *) export PATH="$PNPM_HOME/bin:$PATH" ;;
esac
# pnpm end
