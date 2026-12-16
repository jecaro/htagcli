{
  inputs.nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

  inputs.htaglib-src =
    {
      url = "github:jecaro/htaglib/add-property-api";
      flake = false;
    };

  outputs = { self, nixpkgs, htaglib-src }:
    let
      supportedSystems = [ "x86_64-linux" "x86_64-darwin" "aarch64-linux" ];
      forAllSystems = f: nixpkgs.lib.genAttrs supportedSystems (system: f system);
      nixpkgsFor = forAllSystems (system: import nixpkgs {
        inherit system;
        overlays = [ self.overlay ];
      });
    in
    {
      overlay = (final: prev: {
        htagcli = import ./htagcli.nix final;

        haskellPackages = prev.haskellPackages.override {
          overrides = hfinal: hprev: {
            # Use our fork of htaglib
            htaglib = prev.haskell.lib.addExtraLibrary
              (hprev.callCabal2nix "htaglib" htaglib-src { })
              final.taglib;
          } // prev.lib.optionalAttrs prev.stdenv.hostPlatform.isMusl {
            # The musl cabal2nix depends on jemalloc, whose tests fail on musl:
            # generate nix expressions with the glibc one instead
            cabal2nix-unstable =
              nixpkgs.legacyPackages.${prev.stdenv.buildPlatform.system}.haskellPackages.cabal2nix-unstable;
          };
        };

      });
      packages = forAllSystems (system: {
        htagcli = nixpkgsFor.${system}.htagcli;
        htagcli-static = nixpkgsFor.${system}.pkgsMusl.htagcli;
      });
      defaultPackage = forAllSystems (system: self.packages.${system}.htagcli);
      checks = self.packages;
      devShell = forAllSystems (system:
        let haskellPackages = nixpkgsFor.${system}.haskellPackages;
        in
        haskellPackages.shellFor {
          packages = p: [ self.packages.${system}.htagcli ];
          withHoogle = true;
          buildInputs = with haskellPackages; [
            cabal-gild
            cabal-install
            ghcid
            haskell-language-server
          ];
        });
    };
}
