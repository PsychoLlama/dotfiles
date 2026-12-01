{ platform, define, ... }:

let
  inherit (platform.programs) claude;
in

{
  unit = define.component {
    provides = [
      (claude.plugin ({
        name = "rust-lsp";
        description = "Rust Language Server for Claude Code.";

        lsp.rust = {
          command = "rust-analyzer";
          extensionToLanguage.".rs" = "rust";
        };
      }))
    ];
  };
}
