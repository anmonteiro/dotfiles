{
  description = "Piaf Nix Flake";

  # Same public cache as this machine's nix.conf and nix-overlays.
  nixConfig = {
    extra-substituters = "https://anmonteiro.nix-cache.workers.dev";
    extra-trusted-public-keys = "ocaml.nix-cache.com-1:/xI2h2+56rwFfKyyFVbkJSeGqSIYMC/Je+7XXqGKDIY=";
  };

  inputs = {
    nixpkgs.url = "github:anmonteiro/nix-overlays";
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    neovim-src = {
      url = "github:neovim/neovim/master";
      flake = false;
    };
  };
  outputs =
    {
      self,
      nixpkgs,
      nixos-hardware,
      neovim-src,
    }:
    let
      forAllSystems =
        f:
        nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed (
          system:
          let
            pkgs = nixpkgs.legacyPackages.${system}.extend (
              self: super: {
                neovim-src = neovim-src;
                # Overlay exposes the Neovim plugin as fff-nvim; pkgs.fff is a
                # different package (fff-2.2). Keep the profile attr as `fff`.
                fff = super.fff-nvim;
              }
            );
          in
          f pkgs
        );
    in
    let
      system = "x86_64-linux";
    in
    rec {
      legacyPackages = forAllSystems (pkgs: pkgs);
      packages = forAllSystems (pkgs: {
        git-cow = pkgs.callPackage ./nix/homies/git-cow { };
        dotfiles = pkgs.buildEnv {
          name = "dotfiles";
          paths =
            pkgs.callPackage ./nix/homies/common-packages.nix { }
            ++ pkgs.callPackage ./nix/homies/nixenv-packages.nix { };
        };
      });
      nixosConfigurations = import ./nix/nixos-configurations.nix {
        inherit nixos-hardware;
        nixosSystem = nixpkgs.lib.nixosSystem;
        pkgs = legacyPackages."${system}";
      };
    };
}
