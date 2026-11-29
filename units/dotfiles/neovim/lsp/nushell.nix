{ units, define, ... }:

let
  inherit (units) neovim;
in

{
  unit = define.unit {
    provides = [
      (neovim.server {
        name = "nushell";
        cmd = [
          "nu"
          "--lsp"
        ];
        filetypes = [ "nu" ];
        root_markers = [ ".git/" ];
      })
    ];
  };
}
