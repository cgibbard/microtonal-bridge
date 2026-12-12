{
  description = "MIDI bridge from channel-per-octave microtonal input to MPE";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      # ALSA only
      forAllSystems =
        f: nixpkgs.lib.genAttrs [ "x86_64-linux" "aarch64-linux" ] (system: f nixpkgs.legacyPackages.${system});
    in
    {
      packages = forAllSystems (pkgs: {
        default = pkgs.haskellPackages.callCabal2nix "microtonal-bridge" (pkgs.lib.fileset.toSource {
          root = ./.;
          fileset = pkgs.lib.fileset.unions [
            ./microtonal-bridge.cabal
            ./app
            ./cbits
            ./scales
            ./src
            ./test
          ];
        }) { };
      });

      devShells = forAllSystems (pkgs: {
        default = pkgs.haskellPackages.shellFor {
          packages = _: [ self.packages.${pkgs.stdenv.hostPlatform.system}.default ];
          nativeBuildInputs = [ pkgs.cabal-install ];
        };
      });
    };
}
