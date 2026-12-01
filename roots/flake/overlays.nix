# Patches to upstream packages, offered to other flakes too.
{ flake, define, ... }:

{
  unit = define.component {
    provides = [ (flake.overlay (import ../../pkgs/overlays.nix)) ];
  };
}
