{
  description = "Piaf Nix Flake";

  inputs = {
    nixpkgs.url = "github:anmonteiro/nix-overlays";
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    neovim-src = {
      url = "github:neovim/neovim/master";
      flake = false;
    };
    fff-cli = {
      url = "github:anmonteiro/fff-cli";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.fff.inputs.nixpkgs.follows = "nixpkgs/nixpkgs";
    };
  };
  outputs =
    {
      self,
      nixpkgs,
      nixos-hardware,
      neovim-src,
      fff-cli,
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
                fff = fff-cli.packages.${system}.fff-nvim;
                fff-cli = fff-cli.packages.${system}.default;
                fff-mcp = fff-cli.packages.${system}.fff-mcp;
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
