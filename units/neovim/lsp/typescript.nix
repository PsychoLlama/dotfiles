{ units, define, ... }:

let
  inherit (units) neovim;
in

{
  unit = define.unit {
    provides = [
      (neovim.server {
        name = "typescript";
        cmd = pkgs: [
          "${pkgs.unstable.typescript-language-server}/bin/typescript-language-server"
          "--stdio"
        ];
        filetypes = [
          "typescript"
          "typescriptreact"
          "javascript"
          "javascriptreact"
        ];

        root_markers = [
          "tsconfig.json"
          ".git/"
        ];
      })

      (neovim.tool (pkgs: pkgs.unstable.unzip))
      (neovim.tool (pkgs: pkgs.unstable.yarn))
    ];
  };
}
