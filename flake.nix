{
  description = "warpy-server built with Nix, for its tests and documentation";

  # The binary cache of the project (haskoin-store's docs/nix.md, "The binary
  # cache for development"). Nix reads it only from the flake itself.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # lib.haskellFlake, which makes the outputs
    tools.url = "github:jprupp/tools";
    # TEMPORARY: bytewise, whose Data.Bytewise.Json is the JSON of both, until
    # it is on Hackage
    bytewise = {
      url = "github:jprupp/bytewise/e518fdffb3053295a377c18b9ac3fce8ae4ff25d";
      flake = false;
    };
    # TEMPORARY: warpy at its master commit (see stack.yaml), which carries
    # changes not yet on Hackage under the same version number
    warpy = {
      url = "github:jprupp/warpy/40e9c7b329ac0dc53554bead99d2dfa6b09ffff8";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, tools, bytewise, warpy }: tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "warpy-server";
    root = ./.;
    library = [ ./src ./data ];
    tests = [ ./test ];
    perSystem = pkgs: {
      # our own libraries, not yet in nixpkgs
      overlay = final: prev: {
        bytewise = final.callCabal2nix "bytewise" bytewise { };
        warpy = final.callCabal2nix "warpy" warpy { };
      };
      cabalTools = hs: [ hs.hspec-discover ];
    };
  };
}
