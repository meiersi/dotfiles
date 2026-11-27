# Install with: brew bundle --file=Brewfile
# Leaves from `brew list` on the work Mac (2026), dependencies omitted.
# To cross-check taps/names on the work Mac: brew bundle dump --file=- --no-vscode

brew "stow"

# shell & prompt
brew "bash"
brew "fish"
brew "starship"
brew "direnv"
brew "fzf"
brew "tmux"

# editor; tree-sitter-cli compiles the nvim-treesitter parsers
brew "neovim"
brew "tree-sitter-cli"

# git
brew "git"
brew "git-delta"
brew "gh"
brew "lazygit"
brew "gittuf"

# cli tools
brew "bat"
brew "curl"
brew "eza"
brew "fd"
brew "htop"
brew "jq"       # used by the decode_jwt fish function
brew "ripgrep"
brew "tree"
brew "yq"

# brew "jj"     # jj abbreviations exist in config.fish, but jj isn't brewed on the work Mac

cask "1password"   # SSH agent for ~/.ssh/config (enable in Settings → Developer)
cask "nikitabobko/tap/aerospace"
cask "ghostty"
cask "hiddenbar"
# Docker Sandboxes, from Docker's own tap (install.sh runs `brew trust docker/tap` first)
tap "docker/tap"
cask "docker/tap/sbx"
