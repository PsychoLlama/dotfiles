# `nix shell dotfiles#neovim`: the editor with nobody around it.
{
  flake,
  platform,
  configs,
  self,
  define,
  ...
}:

let
  inherit (platform) neovim;
in

{
  main = define.component {
    uses.neovim = neovim.product;
    provides = { neovim }: [ (flake.per-system.package { inherit neovim; }) ];
  };

  unit = neovim.instance { } [
    configs.neovim.editor
    self.main
  ];
}
