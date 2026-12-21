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
    # TEMPORARY: warpy at its master commit (see stack.yaml), which carries
    # changes not yet on Hackage under the same version number
    warpy = {
      url = "github:jprupp/warpy/e7b95d6db6fe56f161f551eea2296ee61aa877d3";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, tools, warpy }: tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "warpy-server";
    root = ./.;
    library = [ ./src ./data ];
    tests = [ ./test ];
    perSystem = pkgs: {
      # our own library, not yet in nixpkgs: from its release tag
      overlay = final: prev: {
        warpy = final.callCabal2nix "warpy" warpy { };
      };
      cabalTools = hs: [ hs.hspec-discover ];
    };
  };
}
