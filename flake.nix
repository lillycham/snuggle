{
  description = "Reference implementation of RFC 8842, the Snuggle Protocol";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "aarch64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forAll = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
      # The build runs the test suite, so the package is also the check.
      snuggle = pkgs: pkgs.haskellPackages.callCabal2nix "snuggle" ./. { };
    in
    {
      packages = forAll (pkgs: {
        default = snuggle pkgs;
      });

      checks = forAll (pkgs: {
        default = snuggle pkgs;
      });

      devShells = forAll (pkgs: {
        default = pkgs.haskellPackages.shellFor {
          packages = _: [ (snuggle pkgs) ];
          nativeBuildInputs = [
            pkgs.cabal-install
            pkgs.haskell-language-server
          ];
        };
      });
    };
}
