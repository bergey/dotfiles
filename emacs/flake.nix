{
  description = "my emacs config";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils?ref=main";
  };

  outputs = {self, nixpkgs, flake-utils}:
    flake-utils.lib.eachDefaultSystem (system:
      let pkgs = import nixpkgs {
            inherit system;
            overlays = [
              (self: super: {
                tree-sitter-grammars = super.tree-sitter-grammars.overrideScope (final: prev: {
                  tree-sitter-unison =
                    prev.tree-sitter-unison.overrideAttrs {
                      src = pkgs.fetchFromGitHub {
                        owner = "kylegoetz";
                        repo = "tree-sitter-unison";
                        rev = "bd385224a50baa039d0390fc749be0a0a3071b75";
                        hash = "sha256-e4N12UsSnFvhYQjtltyfFpxERcI4dyQapggf4w7WTNM=";
                      };
                      version = "2.1.3-unstable-2026-10-19-test"; # date of commit
                    };
                });
              })
            ];
          };

      in {
        inherit pkgs;
        packages = {
          default = import ./emacs.nix { inherit pkgs; };
          inherit (pkgs.tree-sitter-grammars) tree-sitter-unison allGrammars;
        };
      }
    );
}
