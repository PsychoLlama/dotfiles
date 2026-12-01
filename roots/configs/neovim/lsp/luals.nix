{
  nixpkgs,
  platform,
  define,
  ...
}:

let
  inherit (platform) neovim;
in

{
  unit = define.component {
    uses = { inherit (nixpkgs) pkgs; };

    provides = { pkgs }: [
      (neovim.server {
        name = "luals";
        cmd = [ "${pkgs.unstable.lua-language-server}/bin/lua-language-server" ];
        filetypes = [ "lua" ];
        root_markers = [
          ".git/"
          ".luarc.json"
        ];

        # Reference: https://luals.github.io/wiki/settings/
        settings.Lua = {
          # Using stylua instead.
          format.enable = false;

          # Don't try to dynamically manage library type defs.
          workspace.checkThirdParty = false;
          addonManager.enable = false;
        };
      })
    ];
  };
}
