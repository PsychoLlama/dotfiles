# `nix shell dotfiles#neovim`: the editor with no machine around it.
{
  flake,
  platform,
  configs,
  self,
  define,
  ...
}:

let
  inherit (platform) neovim user;
in

{
  main = define.unit {
    uses.neovim = neovim.product;
    provides = { neovim }: [ (flake.per-system.package { inherit neovim; }) ];
  };

  unit = user.detached { } [
    neovim.main
    configs.neovim.editor
    self.main
  ];
}
