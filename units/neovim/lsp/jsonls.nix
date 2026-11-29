{
  nixpkgs,
  units,
  define,
  ...
}:

let
  inherit (units) neovim;
in

{
  unit = define.unit {
    uses.pkgs = nixpkgs.set;

    provides = { pkgs }: [
      (neovim.server {
        name = "jsonls";
        cmd = [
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
