# What every package set is built with. Goes beside the hosts in a
# `nixpkgs.instance`, never inside one: hosts on one system share the set.
{
  lib,
  nixpkgs,
  flake,
  define,
  ...
}:

{
  unit = define.component {
    uses.overlays = flake.overlay;

    provides = { overlays }: [
      (nixpkgs.overlays.each (lib.attrValues overlays))

      # Installed by `programs.claude`. Stated here because the flake offers
      # the package too, with no machine around it.
      (nixpkgs.config.allow-unfree-packages "claude-code-bin")
    ];
  };
}
