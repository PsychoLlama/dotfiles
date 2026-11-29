# Every overlay my package sets are built with, offered to other flakes too.
{
  flake,
  inputs,
  define,
  ...
}:

{
  unit = define.unit {
    provides = [ (flake.overlay (import ../../../pkgs/overlays.nix inputs)) ];
  };
}
