{ units, define, ... }:

let
  inherit (units) neovim;
in

{
  unit = define.unit {
    provides = [
      (neovim.server {
        name = "taplo";
        cmd = pkgs: [
          "${pkgs.unstable.taplo}/bin/taplo"
          "lsp"
          "stdio"
        ];
        filetypes = [ "toml" ];
        root_markers = [
          ".taplo.toml"
          "taplo.toml"
          ".git/"
        ];
      })
    ];
  };
}
