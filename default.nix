{
  # the nixpkgs pinned in flake.lock, so nix-build and the flake build the same thing
  pkgs ?
    let
      locked = (builtins.fromJSON (builtins.readFile ./flake.lock)).nodes.nixpkgs.locked;
    in
    import (fetchTarball {
      url = "https://github.com/NixOS/nixpkgs/archive/${locked.rev}.tar.gz";
      sha256 = locked.narHash;
    }) { },
}:
pkgs.haskellPackages.callCabal2nix "microtonal-bridge" (pkgs.lib.fileset.toSource {
  root = ./.;
  fileset = pkgs.lib.fileset.unions [
    ./microtonal-bridge.cabal
    ./app
    ./cbits
    ./scales
    ./src
    ./test
  ];
}) { }
