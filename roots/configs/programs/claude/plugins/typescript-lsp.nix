{ platform, define, ... }:

let
  inherit (platform.programs) claude;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) unstable; };

    provides = { unstable }: [
      (claude.plugin (
        {
          lib,
          config,
          ...
        }:

        {

          name = "typescript-lsp";
          description = "TypeScript Language Server for Claude Code.";

          lsp.typescript = {
            command = lib.getExe' unstable.typescript-language-server "typescript-language-server";
            args = [ "--stdio" ];
            extensionToLanguage = {
              ".ts" = "typescript";
              ".tsx" = "typescriptreact";
            };
          };
        }
      ))
    ];
  };
}
