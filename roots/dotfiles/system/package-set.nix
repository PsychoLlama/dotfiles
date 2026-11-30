# What every package set of mine is built with. Goes beside the hosts in a
# `nixpkgs.instance`, never inside one: hosts on one system share the set.
{
  lib,
  nixpkgs,
  flake,
  define,
  ...
}:

{
  unit = define.unit {
    uses.overlays = flake.overlay;

    provides = { overlays }: [
      (nixpkgs.overlays.each (lib.attrValues overlays))

      # Unfree licenses. To be replaced with libre alternatives.
      (map nixpkgs.config.allow-unfree-packages [
        "claude-code-bin"
        "spotify"
      ])
    ];
  };
}
