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
        name = "typescript";
        cmd = [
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

      (neovim.tool pkgs.unstable.unzip)
      (neovim.tool pkgs.unstable.yarn)
    ];
  };
}
