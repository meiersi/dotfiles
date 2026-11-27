#!/usr/bin/env bash
# Bootstrap a macOS machine from this repo. Run from the repo root. Safe to re-run.
set -euo pipefail
cd "$(dirname "$0")"

PACKAGES=(fish git tmux ghostty aerospace starship lazygit nvim ideavim ssh)

# A fresh Homebrew install isn't on PATH until the shell profile is set up.
if ! command -v brew >/dev/null && [ -x /opt/homebrew/bin/brew ]; then
  eval "$(/opt/homebrew/bin/brew shellenv)"
fi
if ! command -v brew >/dev/null; then
  echo "Install Homebrew first: https://brew.sh" >&2
  exit 1
fi

# Docker's install docs ask to trust their tap before installing sbx from it.
brew tap docker/tap
brew trust docker/tap || echo "warning: 'brew trust docker/tap' failed; installing sbx may fail" >&2

brew bundle --file=Brewfile

# ssh refuses a group/world-writable ~/.ssh; create it before stow does.
mkdir -p -m 700 "$HOME/.ssh"

# --no-folding: create real directories and link only files, so that tools
# writing into e.g. ~/.config/fish/functions (fisher) don't write into this repo.
# Fails without changing anything if a target file already exists; move it away
# (or run `stow --adopt <pkg>` and review the diff) and re-run.
stow --dir=stow --target="$HOME" --no-folding --restow "${PACKAGES[@]}"

if [ ! -f "$HOME/.gitconfig.local" ]; then
  read -rp "git user.email for this machine: " email
  printf '[user]\n\temail = %s\n' "$email" > "$HOME/.gitconfig.local"
fi

# fish plugins listed in ~/.config/fish/fish_plugins
fish -c 'type -q fisher; or begin; curl -sL https://raw.githubusercontent.com/jorgebucaran/fisher/main/functions/fisher.fish | source; end; fisher update'

# tmux plugin manager + plugins from ~/.tmux.conf
if [ ! -d "$HOME/.tmux/plugins/tpm" ]; then
  git clone https://github.com/tmux-plugins/tpm "$HOME/.tmux/plugins/tpm"
fi
"$HOME/.tmux/plugins/tpm/bin/install_plugins"

echo "Done. See \"After install.sh\" in README.md for the manual steps."
