#!/usr/bin/env bash

#source "${HOME}/.profile"

[ -f "$SYSCONFDIR/profile.d/bash_completion.sh" ] && source "$SYSCONFDIR/profile.d/bash_completion.sh"

[ -f ~/.fzf.bash ] && source ~/.fzf.bash

export AWS_PROFILE=softmax

[ -f "$HOME/.local/share/bin/env" ] && . "$HOME/.local/share/bin/env"

# Vite+ bin (https://viteplus.dev)
if [ -f "$HOME/.vite-plus/env" ]; then
  . "$HOME/.vite-plus/env"
elif [ -f "$HOME/.config/vite-plus/env" ]; then
  . "$HOME/.config/vite-plus/env"
fi

# Prefer the user-local Corepack shim in Git Bash.
if [[ $OSTYPE == msys* && -n ${LOCALAPPDATA:-} ]]; then
  corepack_shims=$(cygpath -u "$LOCALAPPDATA/corepack-tools")
  if [[ -x "$corepack_shims/pnpm" && ${PATH%%:*} != "$corepack_shims" ]]; then
    export PATH="$corepack_shims:$corepack_shims/node_modules/.bin:$PATH"
  fi
  unset corepack_shims
fi

# Added by Antigravity CLI installer
export PATH="$HOME/.local/bin:$PATH"
