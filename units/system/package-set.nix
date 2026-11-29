{
  lib,
  nixpkgs,
  units,
  inputs,
  self,
  define,
  ...
}:

let
  inherit (units.platform) nixos;
in

{
  unit = define.group {
    includes = [
      self.main
      self.registry
    ];
  };

  # What every package set of mine is built with, on a machine or off.
  main = define.unit {
    provides = [
      (map nixpkgs.overlays (lib.attrValues (import ../../pkgs/overlays.nix inputs)))

      # Unfree licenses. To be replaced with libre alternatives.
      (map nixpkgs.config.unfree-packages [
        "claude-code-bin"
        "spotify"
      ])
    ];
  };

  registry = define.unit {
    provides = [
      (nixos.module (
        { lib, ... }:

        {
          # Pin `<nixpkgs>` and `flake:nixpkgs` to match system packages.
          nixpkgs.flake = {
            source = lib.mkForce inputs.nixpkgs-unstable; # Stable is dumb. Live a little.
            setNixPath = lib.mkForce true;
            setFlakeRegistry = true;
          };
        }
      ))
    ];
  };
}
