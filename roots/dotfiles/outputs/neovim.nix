# `nix shell dotfiles#neovim`: the editor with no machine around it.
{
  flake,
  units,
  self,
  define,
  ...
}:

let
  inherit (units) neovim;
  inherit (units.platform) user;
in

{
  main = define.unit {
    uses.neovim = neovim.product;
    provides = { neovim }: [ (flake.per-system.package { inherit neovim; }) ];
  };

  unit = user.detached { } [
    neovim.main
    neovim.profiles.full.unit
    self.main
  ];
}
