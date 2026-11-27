# Tools for using these dotfiles on Linux, e.g. in a Docker sandbox, pinned by flake.lock.
# sandbox-setup.sh installs them with `nix profile install .#sandbox-tools`.
# Update the pins with `nix flake update`.
{
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = { nixpkgs, ... }: {
    packages = nixpkgs.lib.genAttrs [ "aarch64-linux" "x86_64-linux" ] (system:
      let pkgs = nixpkgs.legacyPackages.${system};
      in {
        sandbox-tools = pkgs.buildEnv {
          name = "sandbox-tools";
          paths = with pkgs; [
            stow
            neovim
            tree-sitter # compiles the nvim-treesitter parsers, with gcc
            gcc
            fzf # fzf-lua
            ripgrep
            fd
          ];
        };
      });
  };
}
