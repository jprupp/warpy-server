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
      url = "github:jprupp/bytewise/23be95351e6ea19a3ef651266c88c7c7e7a04fe8";
      flake = false;
    };
    # TEMPORARY: warpy at its master commit (see stack.yaml), which carries
    # changes not yet on Hackage under the same version number
    warpy = {
      url = "github:jprupp/warpy/2adbb4c40f919ac016bc52e6d588d5870cc8f90b";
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
