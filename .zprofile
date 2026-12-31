[[ -f ~/.secrets ]] && source ~/.secrets

export LANG=en_US.UTF-8
export LC_ALL=en_US.UTF-8
export EDITOR="emacsclient -a ''"
export VISUAL="$EDITOR"

eval "$(/opt/homebrew/bin/brew shellenv)"

export JAVA_HOME="$(/usr/libexec/java_home 2>/dev/null)"
export PNPM_HOME="$HOME/Library/pnpm"

typeset -U path
path=(
  $PNPM_HOME/bin
  ~/.local/bin
  $path
)
