{ platform, define, ... }:

let
  inherit (platform.programs) claude;
in

{
  unit = define.component {
    provides = [
      (claude.plugin ({
        name = "nushell-lsp";
        description = "Nushell Language Server for Claude Code.";

        lsp.nushell = {
          command = "nu";
          args = [ "--lsp" ];
          extensionToLanguage.".nu" = "nu";
        };
      }))
    ];
  };
}
