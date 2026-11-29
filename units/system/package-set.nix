{
  lib,
  nixpkgs,
  units,
  inputs,
  define,
  ...
}:

let
  inherit (units.platform) nixos;
in

{
  unit = define.unit {
    provides = [
      (map nixpkgs.overlays (lib.attrValues inputs.self.overlays))

      # Unfree licenses. To be replaced with libre alternatives.
      (map nixpkgs.config.unfree-packages [
        "claude-code-bin"
        "spotify"
      ])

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
