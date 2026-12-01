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

    provides =
      { unstable }:

      let
        # 4.10.0 opens with a CommonJS `require` but contains `import.meta`, so
        # Node loads each server as ESM and `require` is undefined. Define it.
        servers = unstable.vscode-langservers-extracted.overrideAttrs (old: {
          postInstall = (old.postInstall or "") + ''
            for main in "$out"/lib/node_modules/vscode-langservers-extracted/lib/*/node/*ServerMain.js; do
              sed -i '1i import { createRequire as __nixCreateRequire } from "module"; const require = __nixCreateRequire(import.meta.url);' "$main"
            done
          '';
        });
      in

      [
        (neovim.server {
          name = "jsonls";
          cmd = [
            "${servers}/bin/vscode-json-language-server"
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
