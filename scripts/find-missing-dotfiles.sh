#!/usr/bin/env bash
# Run on the WORK Mac from the repo root. Lists config files that exist there
# but are not (yet) in stow/. With --copy, copies the "safe" ones into the
# matching stow package. Review every copied file before committing: this repo is public.
set -uo pipefail
cd "$(dirname "$0")/.."
copy=false; [ "${1:-}" = "--copy" ] && copy=true

# package:path-relative-to-$HOME  (files without obvious secrets)
SAFE=(
  "vim:.vimrc"
  "git:.gitexclude"
  "git:.config/git/ignore"
  "git:.config/git/attributes"
  "jj:.config/jj/config.toml"
  "gh:.config/gh/config.yml"
  "direnv:.config/direnv/direnv.toml"
  "direnv:.config/direnv/direnvrc"
  "bat:.config/bat/config"
  "htop:.config/htop/htoprc"
  "tmux:.config/tmux/tmux.conf"
  "lazygit:.config/lazygit/config.yml"
  "ghostty:Library/Application Support/com.mitchellh.ghostty/config"
  "aerospace:.config/aerospace/aerospace.toml"
  "eza:.config/eza/theme.yml"
)
# Shown for manual review only, never copied (may contain secrets / host names).
REVIEW=(
  .ssh/config .bashrc .bash_profile .profile .zshrc .zprofile .inputrc
  .config/gh/hosts.yml .npmrc .docker/config.json
)

echo "== Candidate files not yet in stow/"
for entry in "${SAFE[@]}"; do
  pkg=${entry%%:*}; rel=${entry#*:}
  src="$HOME/$rel"; dst="stow/$pkg/$rel"
  [ -f "$src" ] && [ ! -L "$src" ] && [ ! -e "$dst" ] || continue
  echo "  $rel  -> $dst"
  if $copy; then mkdir -p "$(dirname "$dst")" && cp "$src" "$dst"; fi
done

echo "== Review manually (not copied)"
for rel in "${REVIEW[@]}"; do [ -f "$HOME/$rel" ] && echo "  ~/$rel"; done

echo "== fish files not managed by fisher and not in stow/fish"
managed=$(fish -c 'for v in (set -n | string match "_fisher_*_files"); echo $$v; end' 2>/dev/null | tr ' ' '\n' | sed "s|^~|$HOME|")
find "$HOME/.config/fish" -type f -name '*.fish' | while read -r f; do
  rel=${f#"$HOME"/}
  grep -qxF "$f" <<<"$managed" && continue
  [ -e "stow/fish/$rel" ] && continue
  echo "  ~/$rel"
done
