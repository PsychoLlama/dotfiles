# `nix shell dotfiles#neovim`: the editor with no machine around it.
{
  flake,
  dotfiles,
  self,
  define,
  ...
}:

let
  inherit (dotfiles) neovim;
  inherit (dotfiles.platform) user;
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
