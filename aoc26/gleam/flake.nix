{
  description = "A very basic flake";

  inputs = {
    nixpkgs.url = "nixpkgs";
  };

  outputs =
    { self, nixpkgs }:
    let
      forEachSystem = (
        f:
        nixpkgs.lib.genAttrs
          [
            "aarch64-darwin"
            "x86_64-linux"
          ]
          (
            system:
            f {
              inherit system;
              pkgs = import nixpkgs { inherit system; };
            }
          )
      );
    in
    {
      devShells = forEachSystem (
        { pkgs, ... }:
        {
          default = pkgs.mkShell {
            packages =
              with pkgs;
              [
                gleam
                beamPackages.erlang
                rebar3
              ]
              ++ lib.optional stdenv.hostPlatform.isLinux inotify-tools
              ++ lib.optional stdenv.hostPlatform.isDarwin terminal-notifier
              ++ lib.optional stdenv.hostPlatform.isDarwin fswatch;
          };
        }
      );
    };
}
