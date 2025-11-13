{
  description =
    "Nix flake packaging the hs-vcard library and offering a dev shell";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };
        inherit (pkgs) lib;
        haskellPackages = pkgs.haskellPackages;
        hs-vcard = haskellPackages.callCabal2nix "hs-vcard" (lib.cleanSource ./.) { };
      in {
        packages = { default = hs-vcard; };

        devShells.default = pkgs.haskellPackages.shellFor  {
          packages = p: [ hs-vcard ];
          buildInputs = [
            haskellPackages.fourmolu
            haskellPackages.cabal-install
            haskellPackages.ghc
            haskellPackages.hlint
            haskellPackages.ghcid
            haskellPackages.haskell-language-server
            haskellPackages.cabal-fmt
          ];
        };
      });
}
