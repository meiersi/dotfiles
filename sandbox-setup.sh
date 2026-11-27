#!/usr/bin/env bash
# Sets up these dotfiles in a Linux sandbox: installs the tools from flake.nix and
# links the stow packages below into $HOME. Safe to re-run; prints only what it changed.
# The sbx workspace bootstrap (scripts/bootstrap.sh) runs it before each prompt.
set -euo pipefail
cd "$(dirname "$0")"
export PATH="$HOME/.nix-profile/bin:$PATH"

# Packages that make sense in a sandbox. Not git: the sandbox owns ~/.gitconfig.
PACKAGES=(nvim)

log="${XDG_CACHE_HOME:-$HOME/.cache}/dotfiles-sandbox-setup.log"
mkdir -p "$(dirname "$log")"
quietly() { # <cmd>...: runs cmd with its output in $log; shows the log's tail on failure
  "$@" >>"$log" 2>&1 || { tail -n 15 "$log"; echo "dotfiles: '$*' failed; full output in $log" >&2; return 1; }
}

command -v nix >/dev/null || { echo "dotfiles: nix is not installed; skipping sandbox setup" >&2; exit 0; }

# Tools, reinstalled when flake.nix or flake.lock change.
stamp="${XDG_STATE_HOME:-$HOME/.local/state}/dotfiles-sandbox-tools"
want="$(cat flake.nix flake.lock | sha256sum | cut -d' ' -f1)"
if [ "$(cat "$stamp" 2>/dev/null)" != "$want" ]; then
  echo "dotfiles: installing sandbox-tools from flake.nix (first time: a few minutes)"
  nix --extra-experimental-features nix-command profile remove sandbox-tools >/dev/null 2>&1 || true
  quietly nix --extra-experimental-features "nix-command flakes" profile install ".#sandbox-tools"
  mkdir -p "$(dirname "$stamp")"
  echo "$want" > "$stamp"
fi

# Links: stow prints a LINK line for each link it creates and nothing otherwise.
# It refuses to replace an existing real file; move that file away and re-run.
for p in "${PACKAGES[@]}"; do
  if ! out="$(stow --dir=stow --target="$HOME" --no-folding -v "$p" 2>&1)"; then
    echo "$out" >&2
    echo "dotfiles: stow $p failed; move the conflicting files away and re-run $0" >&2
    exit 1
  fi
  grep -q '^LINK' <<<"$out" && echo "dotfiles: linked stow/$p into ~"
done
exit 0
