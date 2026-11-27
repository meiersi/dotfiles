# dotfiles

My macOS setup, managed with [GNU stow](https://www.gnu.org/software/stow/):
fish + starship, tmux, Ghostty, AeroSpace, lazygit + delta, Neovim, IdeaVim, and the
1Password SSH agent. Homebrew packages are listed in the `Brewfile`.

## Setting up a new Mac

1. **Install Homebrew** (this also installs the Xcode command line tools, which provide `git`):

       /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"

2. **Clone this repo** over HTTPS (SSH keys only become available once 1Password
   is set up). It can live anywhere, but the symlinks point into it, so don't move
   it afterwards. If you do, run `./install.sh` again from the new location.

       mkdir -p ~/p && git clone https://github.com/meiersi/dotfiles ~/p/dotfiles
       cd ~/p/dotfiles

3. **Run the installer**:

       ./install.sh

   It
   - trusts the `docker/tap` Homebrew tap (needed for `sbx`) and runs `brew bundle`,
   - creates `~/.ssh` with mode 700 and symlinks all packages under `stow/` into `$HOME`,
   - asks for this machine's git email and writes it to `~/.gitconfig.local`,
   - installs the fish plugins from `fish_plugins` with [fisher](https://github.com/jorgebucaran/fisher),
   - installs [tpm](https://github.com/tmux-plugins/tpm) and the tmux plugins from `.tmux.conf`.

   It is safe to re-run. If stow reports a conflict, a real file already exists
   where a symlink should go: see [Adopting an existing machine](#adopting-an-existing-machine).

4. **Finish the setup by hand**, as described in the next section.

### After install.sh

- **1Password:** sign in, then enable *Settings → Developer → Use the SSH agent*.
  Check with `ssh -T git@github.com`, then switch this repo to SSH:
  `git remote set-url origin git@github.com:meiersi/dotfiles.git`.
- **AeroSpace:** open it once and grant Accessibility access. The config has
  `start-at-login = false`, so add it to the login items (or flip that setting) if
  it should start automatically.
- **Hidden Bar:** open it once and enable *Start Hidden Bar when I log in* in its preferences.
- **Ghostty** starts `/opt/homebrew/bin/fish` itself, so changing the login shell is
  optional. To make fish the login shell everywhere anyway:

      echo /opt/homebrew/bin/fish | sudo tee -a /etc/shells
      chsh -s /opt/homebrew/bin/fish

- **sbx** (Docker Sandboxes): run `sbx login`.
- **Node** (optional): `nvm install lts` (`nvm` comes from the nvm.fish plugin).
- **IdeaVim** (optional): install IntelliJ and the IdeaVim plugin; `~/.ideavimrc` is already linked.
- **Machine-specific config** that shouldn't be in this public repo goes in the
  untracked `~/.gitconfig.local` (e.g. a work email) and `~/.ssh/config.local`
  (e.g. extra hosts).

## Adopting an existing machine

On a machine whose config files already exist as regular files, stow refuses to
overwrite them. Either delete the files that the repo already has, or let stow
move them into the repo and then compare with git:

    stow --adopt <package>   # replaces the repo copy with the machine's file
    git diff                 # keep what you want, `git checkout -- <file>` the rest

Use `scripts/find-missing-dotfiles.sh` to find config files on that machine
that aren't in the repo yet. With `--copy`, it copies the safe ones into `stow/`.
Review everything before committing, because this repo is public.

## Compatibility links (temporary)

The work Mac was set up by symlinking into `work_2026/` and the old top-level
folders, before this repo used stow. To keep that working, `work_2026/` still
exists. Every file that moved to `stow/` or `scripts/` is now a symlink to its
new location, so there is one real copy of each config. Two exceptions:
`work_2026/.gitconfig` is still the original file (with the work email), and the
fish plugin files plus `fish_variables` are still tracked there.
The top-level `bash`, `vim`, `git`, ... entries are symlinks into `archive/`.

Once the work Mac has been switched to stow (see above), delete `work_2026/` and
the top-level symlinks:

    find . -maxdepth 1 -type l -delete && git rm -r work_2026

## Layout

Each directory in `stow/` is one package whose contents mirror `$HOME`:

| package     | links                                                                  |
|-------------|------------------------------------------------------------------------|
| `aerospace` | `~/.aerospace.toml`                                                    |
| `fish`      | `~/.config/fish/{config.fish,fish_plugins,functions/*,conf.d/*}`       |
| `ghostty`   | `~/.config/ghostty/config`                                             |
| `git`       | `~/.gitconfig` (includes `~/.gitconfig.local`)                         |
| `ideavim`   | `~/.ideavimrc`                                                         |
| `lazygit`   | `~/Library/Application Support/lazygit/config.yml`                     |
| `nvim`      | `~/.config/nvim/{init.lua,nvim-pack-lock.json}`                        |
| `ssh`       | `~/.ssh/config` (1Password SSH agent; includes `~/.ssh/config.local`)  |
| `starship`  | `~/.config/starship.toml`                                              |
| `tmux`      | `~/.tmux.conf`                                                         |

Other files:

- `Brewfile`: Homebrew formulae and casks (top-level packages only).
- `install.sh`: the bootstrap script described above.
- `sandbox-setup.sh`, `flake.nix`: setup for Linux sandboxes, see below.
- `.stowrc`: sets `--dir=stow --target=~ --no-folding` for `stow` run from the repo root.
- `scripts/`: tools that aren't dotfiles (QMK build for the Voyager keyboard, a
  Signed-off-by `prepare-commit-msg` git hook).
- `archive/`: configs from older Linux setups (bash, vim, i3, xmonad, ...),
  kept for reference only. Nothing there is used.

Not tracked on purpose: the plugin files fisher installs, `fish_variables` (fish
recreates it), `~/.gitconfig.local`, `~/.ssh/config.local`, and anything containing secrets.

## Day to day

Run these from the repo root:

    stow -R fish             # re-link a package after adding/removing files in it
    stow -D fish             # remove a package's links
    stow -n -v fish          # dry run: show what would be linked

- **Track a new config file:** move it to the same relative path inside a package
  (or a new `stow/<package>/`) and run `stow -R <package>`. Add new packages to
  `PACKAGES` in `install.sh` and to the table above.
- **Edit config:** edit the file in `~` as usual; it's a symlink into the repo,
  so the change shows up in `git status`.
- **Fish plugins:** `fisher install <plugin>` / `fisher remove <plugin>` updates
  `fish_plugins` in the repo through the symlink. Commit that file.
- **Homebrew:** add packages to the `Brewfile` and run `brew bundle`. To see what's
  installed but not listed there: `brew bundle cleanup` (dry run without `--force`).
- **Neovim plugins:** listed in `vim.pack.add()` in `init.lua`, pinned in
  `nvim-pack-lock.json`. A new machine installs the pinned revisions on first start.
  `:lua vim.pack.update()` shows a diff of available updates; confirm with `:write`,
  then commit the lockfile. Treesitter parsers are compiled locally, which needs
  `tree-sitter` and a C compiler.

## Linux sandboxes

`sandbox-setup.sh` sets these dotfiles up in a Linux sandbox, such as a Docker
sandbox (`sbx`), whose workspace bootstrap runs it automatically. It
- installs `sandbox-tools` from `flake.nix` (Neovim, stow, tree-sitter, gcc, fzf,
  ripgrep, fd) into the nix profile, pinned by `flake.lock`, and reinstalls them
  when either file changes. Run `nix flake update` to update them.
- links the stow packages listed in its `PACKAGES` (only `nvim` for now) into `$HOME`.

Neovim comes from nixpkgs because the config needs Nvim 0.12 or newer, and Debian's
package is older. The first `nvim` start installs the plugins and parsers.

`unnamedplus` copies through the sandbox's `wl-copy` shim. Enable it once on the
host with `sbx settings set clipboard.textCopy true`.
