{
  description = "trackkat's development tools";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
    in
    {
      # As .github/workflows/build.yml builds and checks with.
      devShells.${system}.default = pkgs.mkShell {
        packages = [
          pkgs.haskell.compiler.ghc914
          pkgs.cabal-install
          pkgs.haskellPackages.fourmolu
          pkgs.pkg-config
          # For tools/wine.sh: the Windows programs, built and run under Wine.
          pkgs.wineWow64Packages.stable
        ];
        buildInputs = [ pkgs.libusb1 ];
      };
    };
}
