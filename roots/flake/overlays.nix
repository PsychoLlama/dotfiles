# Every overlay my package sets are built with, offered to other flakes too.
{ flake, define, ... }:

{
  unit = define.component {
    uses = { inherit (flake) inputs; };
    provides = { inputs }: [ (flake.overlay (import ../../pkgs/overlays.nix inputs)) ];
  };
}
