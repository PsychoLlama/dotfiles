{
  platform,
  define,
  ...
}:

let
  inherit (platform) neovim;
in

{
  unit = define.component {
    uses = {
      inherit (platform.pkgs) unstable;
    };

    provides = { unstable }: [
      (neovim.server {
        name = "luals";
        cmd = [ "${unstable.lua-language-server}/bin/lua-language-server" ];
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
