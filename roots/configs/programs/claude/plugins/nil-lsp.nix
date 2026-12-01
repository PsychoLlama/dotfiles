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

          name = "nil-lsp";
          description = "Nil (nix) Language Server for Claude Code.";

          lsp.nil = {
            command = lib.getExe unstable.nil;
            extensionToLanguage.".nix" = "nix";
          };
        }
      ))
    ];
  };
}
