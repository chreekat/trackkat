{
  description = "trackkat's development tools";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      # Not in nixpkgs: its release's static binary.
      tilia = pkgs.stdenvNoCC.mkDerivation rec {
        pname = "tilia";
        version = "0.2.0.1";
        src = pkgs.fetchurl {
          url = "https://github.com/mrkkrp/tilia/releases/download/v${version}/tilia-${version}-x86_64-linux.tar.gz";
          hash = "sha256-MI1N9jYBgg4PyMtvASZjItdsOgTtoJTrUjBXn54CXv4=";
        };
        sourceRoot = ".";
        installPhase = "install -Dm755 tilia $out/bin/tilia";
      };
    in
    {
      # As .github/workflows/build.yml builds and checks with.
      devShells.${system}.default = pkgs.mkShell {
        packages = [
          pkgs.haskell.compiler.ghc914
          pkgs.cabal-install
          tilia
          pkgs.pkg-config
          # For tools/wine.sh: the Windows programs, built and run under Wine.
          pkgs.wineWow64Packages.stable
        ];
        buildInputs = [ pkgs.libusb1 ];
      };
    };
}
