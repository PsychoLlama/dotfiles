{ platform, define, ... }:

let
  inherit (platform) neovim;
in

{
  unit = define.component {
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
