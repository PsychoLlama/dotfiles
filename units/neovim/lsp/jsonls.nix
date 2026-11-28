{ units, define, ... }:

let
  inherit (units) neovim;
in

{
  unit = define.unit {
    provides = [
      (neovim.server {
        name = "jsonls";
        cmd = pkgs: [
          "${pkgs.unstable.vscode-langservers-extracted}/bin/vscode-json-language-server"
          "--stdio"
        ];
        root_markers = [ ".git/" ];
        filetypes = [
          "json"
          "jsonc"
          "json5"
        ];
      })
    ];
  };
}
