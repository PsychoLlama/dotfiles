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
        name = "typescript";
        cmd = [
          "${unstable.typescript-language-server}/bin/typescript-language-server"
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

      (neovim.tool unstable.unzip)
      (neovim.tool unstable.yarn)
    ];
  };
}
