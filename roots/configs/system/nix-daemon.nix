{
  host,
  platform,
  inputs,
  self,
  define,
  ...
}:

let
  inherit (inputs) nixpkgs-unstable self;
in

let
  inherit (host) nixos;
in

{
  unit = define.component {
    provides = [
      (nixos.module (
        { lib, pkgs, ... }:

        {
          nix = {
            package = pkgs.nixVersions.latest;

            registry = {
              dotfiles.flake = self;
              unstable.flake = nixpkgs-unstable;
            };

            settings = {
              experimental-features = [
                "nix-command"
                "flakes"
              ];
              flake-registry = null; # Disable default listings.
            };
          };

          # Pin `<nixpkgs>` and `flake:nixpkgs` to match system packages.
          nixpkgs.flake = {
            source = lib.mkForce nixpkgs-unstable; # Stable is dumb. Live a little.
            setNixPath = lib.mkForce true;
            setFlakeRegistry = true;
          };
        }
      ))
    ];
  };
}
