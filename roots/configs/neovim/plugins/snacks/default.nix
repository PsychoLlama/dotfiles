{ platform, define, ... }:

let
  inherit (platform) neovim;
in

{
  unit = define.unit {
    provides = [
      (neovim.plugin {
        name = "snacks-nvim";
        config = ./config.lua;
        opts = {
          input.enabled = true;
          notifier.enabled = true;
        };
      })
    ];
  };
}
