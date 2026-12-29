{
  description = "my home & workstation config";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils?ref=main";
    memex = {
      url = "github:bergey/memex?ref=trunk";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = {self, nixpkgs, flake-utils, memex}:
    flake-utils.lib.eachSystem [ flake-utils.lib.system.x86_64-linux ] (system:
      let
        pkgs = import nixpkgs {
            inherit system;
            config.allowUnfreePredicate = pkg: builtins.elem (nixpkgs.lib.getName pkg) [
              "zoom"
            ];
          };
          kits = import ./global.nix { inherit pkgs system; };
      in {
        inherit pkgs;
        packages = {
          emacs-unison = pkgs.emacsPackages.unison-ts-mode;

          linux-server = pkgs.buildEnv {
            name = "bergey-linux-server";
            paths = with kits; global ++ linux ++ server;
          };

          austenite = pkgs.buildEnv {
            name = "bergey-austenite";
            paths = with kits; global ++ linux ++ workstation ++ linux-workstation ++ rust;
          };

          prandtl = pkgs.buildEnv {
            name = "bergey-linux-workstation";
            paths = with kits; global ++ linux ++ workstation ++ linux-workstation ++ nixos ++ rust ++ [pkgs.zoom-us];
          };

          default = self.packages.${system}.linux-server;
        };
      }) // {
        lib = nixpkgs.lib;
        flake-utils = flake-utils.lib;
        filterAttrs = as: s: nixpkgs.lib.filterAttrs (n: _: nixpkgs.lib.elem n as) s;

        nixosConfigurations = {
          prandtl = nixpkgs.lib.nixosSystem {
            modules = [
              { nixpkgs.overlays = [
                  (self: super: { inherit (memex.packages.x86_64-linux) memex-server; })
                ]; }
              ./prandtl.nix
            ];
          };

          vm = nixpkgs.lib.nixosSystem {
            system = "x86_64-linux";
            modules = [
              ./vm.nix
            ];
          };
        };
      };
}
