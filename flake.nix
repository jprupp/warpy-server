{
  description = "warpy-server built with Nix, for its tests and documentation";

  # The binary cache of the project, named in every flake of jprupp's
  # Haskell packages. Nix takes these settings only from a user that the
  # machine trusts and who accepts them, or from nix.conf (haskoin-store's
  # docs/nix.md, "The binary cache for development").
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # the commit that stack.yaml pins
    warpy = {
      url = "github:jprupp/warpy/a48276c34a756c407033685fddf6e9e5395f4b8f";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, warpy }:
    let
      inherit (nixpkgs) lib;
      # x86_64-linux is the one built and tested; aarch64-linux evaluates
      systems = [ "x86_64-linux" "aarch64-linux" ];
      perSystem = lib.genAttrs systems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          hl = pkgs.haskell.lib.compose;
          # The versions that stack.yaml's snapshot names and nixpkgs lacks
          # or has older, as haskoin-store's flake has them, so that both
          # share their builds: from Hackage by the hash of the release
          # archive, since the copy of Hackage's index in nixpkgs 26.11 is
          # older than some of them.
          overlay = final: prev:
            let
              hackage = pkg: ver: sha256: final.callHackageDirect { inherit pkg ver sha256; } { };
              # a revision of Hackage: the hash of the revised .cabal
              revised = revision: cabal: hl.overrideCabal { inherit revision; editedCabalFile = cabal; };
              c = { };
            in {
              warpy = final.callCabal2nix "warpy" warpy { };
              time-manager = hackage "time-manager" "0.4.2"
                "sha256-tbSqIQWrhEh6rYaKqyRugRNpaBlDkE5xq1/QRLEfIo8=";
              # three tests of warp call curl, which its build lacks
              warp = hl.dontCheck (hackage "warp" "3.4.17"
                "sha256-J6uZtwoJ25G9aJ6IRKu1+Z/m5+4EoI/ZMEtLOScwaCs=");
              # rebuilt because network is: three tests of TLS 1.3 session
              # resumption failed in one of two runs, randomised
              tls = hl.dontCheck prev.tls;
              fast-logger = hackage "fast-logger" "3.2.9"
                "sha256-hLjBona2BHNQnUZfp/+QZvB5EwCw3HyAXtV9FcYRsZ0=";
              network-run = revised "2" "7ab437ee06b989bd8f1db52d8f8d0364001c26d6cfee047c9ac42664964b64ff"
                (hackage "network-run" "0.6.0" "sha256-1XUy8niuPIdjgoEyx7r9ruAE0EKK9GfjSVygLwUsOP8=");
              http2 = hackage "http2" "5.4.9"
                "sha256-mwfT7tLhlLccNe3MRKn/6sJ2MmGogf+7GpT1ntFGAZg=";
              http-semantics = hackage "http-semantics" "0.4.2"
                "sha256-S/14+gi+H4KTZEAKrx8TJgZgZHgsnFvDbYLG97J1xXs=";
              network = hackage "network" "3.2.12.0"
                "sha256-OLWecRLDgqq9CmlS8XVnNtx/7bU0XWKIVRG8hJFunyQ=";
              # Nix runs the tests of the package in its build (doCheck, the
              # default of nixpkgs). The source is only what the build and the
              # tests read, so that a change of the README builds nothing.
              warpy-server = final.callCabal2nix "warpy-server" testSource c;
            };
          librarySource = lib.fileset.toSource {
            root = ./.;
            fileset = lib.fileset.unions [
              ./warpy-server.cabal
              ./LICENSE
              ./src
              ./data
            ];
          };
          # and the tests
          testSource = lib.fileset.toSource {
            root = ./.;
            fileset = lib.fileset.unions [
              (lib.fileset.fromSource librarySource)
              ./test
            ];
          };
          hs = pkgs.haskellPackages.extend overlay;

          # The outputs of haskell-dev's Nix mode (nix/haskell-dev.nix).
          # jailbreak drops the upper bounds of the tests, which may name
          # the versions of Stack's snapshot, newer than those of nixpkgs.
          dev = import ./nix/haskell-dev.nix { inherit lib; inherit (pkgs) haskell; } {
            package = hs.warpy-server;
            source = testSource;
            jailbreak = true;
          };
        in {
          packages = {
            warpy-server = hs.warpy-server;
            default = hs.warpy-server;
            inherit (dev) dev-tests release-tests docs;
          };
          # `nix flake check` builds the package, so it runs the tests
          checks.default = hs.warpy-server;
        });
    in {
      packages = lib.mapAttrs (_: s: s.packages) perSystem;
      checks = lib.mapAttrs (_: s: s.checks) perSystem;
    };
}
