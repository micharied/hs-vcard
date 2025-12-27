{
  description =
    "Nix flake packaging the hs-vcard library and offering a dev shell";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
  };

  outputs = inputs@{ flake-parts, nixpkgs, ... }:
    let
      overlays = [
        (final: prev: {
          haskellPackages = prev.haskellPackages.extend (hself: _hsuper: {
            hs-vcard = hself.callCabal2nix "hs-vcard" (prev.lib.cleanSource ./) { };
          });
        })`
      ];
    in flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      flake.overlays.default = nixpkgs.lib.composeManyExtensions overlays;

      perSystem = { system, pkgs, ... }:
        let
          package = pkgs.haskellPackages.hs-vcard;
        in {
          _module.args.pkgs = import inputs.nixpkgs {
            inherit system overlays;
            config = { };
          };

          packages.default = package;

          devShells.default = pkgs.haskellPackages.shellFor {
            packages = _p: [ package ];
            withHoogle = true;
            nativeBuildInputs = [
              pkgs.cabal-install
              pkgs.haskell-language-server
              pkgs.ghcid
              pkgs.pkg-config
              pkgs.haskellPackages.fourmolu
              pkgs.haskellPackages.hlint
              pkgs.haskellPackages.cabal-fmt
            ];
          };

          formatter = pkgs.nixpkgs-fmt;
        };
    };
}
