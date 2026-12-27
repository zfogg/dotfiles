# Setup fzf
# ---------
if [[ ! "$PATH" == */Users/loomen/src/github.com/zfogg/dotfiles/.local/share/nvim/lazy/fzf/bin* ]]; then
  PATH="${PATH:+${PATH}:}/Users/loomen/src/github.com/zfogg/dotfiles/.local/share/nvim/lazy/fzf/bin"
fi

source <(fzf --zsh)
