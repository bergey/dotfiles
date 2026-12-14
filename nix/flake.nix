{
  description = "A very basic flake";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    memex = {
      url = "github:bergey/memex?ref=trunk";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = {self, nixpkgs, memex}:
    {
      # TODO these only make sense for Linux, and mostly x86
      # do I really want mapAttrs this way?
      lib = nixpkgs.lib;
      packages = builtins.mapAttrs (system: pkgs:
        let kits = import ./global.nix { inherit pkgs system; };
        in {
          emacs-unison = pkgs.emacsPackages.unison-ts-mode;

          linux-server = pkgs.buildEnv {
            name = "bergey-linux-server";
            paths = with kits; global ++ linux ++ server;
          };

          austenite = pkgs.buildEnv {
            name = "bergey-austenite";
            paths = with kits; global ++ linux ++ workstation ++ linux-workstation;
          };

          prandtl = pkgs.buildEnv {
            name = "bergey-linux-workstation";
            paths = with kits; global ++ linux ++ workstation ++ linux-workstation ++ nixos;
          };

          default = self.packages.${system}.linux-server;
        }) nixpkgs.legacyPackages;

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
