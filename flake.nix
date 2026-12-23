{
  description = "Reactivegas - social tool for group of consumers";

  nixConfig = {
    extra-substituters = [ "https://cache.iog.io" ];
    extra-trusted-public-keys = [
      "cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA="
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
    ];
  };

  inputs = {
    haskellNix.url = "github:input-output-hk/haskell.nix";
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    mkdocs.url = "github:paolino/dev-assets?dir=mkdocs";
  };

  outputs = inputs@{ self, nixpkgs, flake-utils, haskellNix, mkdocs, ... }:
    flake-utils.lib.eachSystem [ "x86_64-linux" "aarch64-darwin" ] (system:
      let
        pkgs = import nixpkgs {
          overlays = [ haskellNix.overlay ];
          inherit system;
          inherit (haskellNix) config;
        };
        project = import ./nix/project.nix {
          inherit pkgs;
          inherit (self) rev;
          mkdocs = mkdocs.packages.${system};
        };
        flake = project.flake { };
        # The simulator gates (`just simulator`) run node and, on Linux, a
        # headless chromium inside the dev shell.
        # The attribute set is written out, not merged into the project's: a
        # merge would evaluate the Haskell project to enter any shell.
        devShells = {
          default = flake.devShells.default.overrideAttrs (old: {
            nativeBuildInputs = (old.nativeBuildInputs or [ ])
              ++ [ pkgs.nodejs ]
              ++ pkgs.lib.optional pkgs.stdenv.isLinux pkgs.chromium;
          });
          # What the Lean, corpus and simulator checks run, without the
          # Haskell toolchain. Same packages as the default shell.
          lean = pkgs.mkShell {
            packages = [ pkgs.git pkgs.jq pkgs.just pkgs.lean4 pkgs.nodejs ]
              ++ pkgs.lib.optional pkgs.stdenv.isLinux pkgs.chromium;
          };
          docs = pkgs.mkShell {
            packages = [
              pkgs.mkdocs
              mkdocs.packages.${system}.from-nixpkgs
              mkdocs.packages.${system}.static-i18n
            ];
          };
        };
      in {
        packages = flake.packages // {
          default = flake.packages."reactivegas:exe:server";
        };
        inherit devShells;
        devShell = devShells.default;
      });
}
