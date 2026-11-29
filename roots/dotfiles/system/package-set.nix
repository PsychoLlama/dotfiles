{
  lib,
  nixpkgs,
  flake,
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
    uses.overlays = flake.overlay;

    provides = { overlays }: [
      (nixpkgs.overlays.each (lib.attrValues overlays))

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
