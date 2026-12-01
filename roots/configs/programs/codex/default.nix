{
  lib,
  nixpkgs,
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform.programs) codex;
in

{
  main = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (platform.pkgs) unstable;
    };

    provides =
      { pkgs, unstable }:

      let
        # `writers.writeNuBin` bakes in `pkgs.nushell`, but nushell is installed
        # from the unstable set, so the default writer drags a second nushell
        # (~57MB) into the closure. Rebuild the writer over that interpreter.
        writeNuBin =
          name:
          pkgs.writers.makeScriptWriter {
            interpreter = "${lib.getExe unstable.nushell} --no-config-file";
          } "/bin/${name}";

        localInstructionsHook = pkgs.callPackage ./hooks/_local-instructions.nix {
          inherit writeNuBin;
        };

        autoFormatHook = pkgs.callPackage ./hooks/_auto-format.nix {
          nushell = unstable.nushell;
        };

        # A matcher group that runs one command hook.
        commandHook = command: {
          hooks = [
            {
              type = "command";
              command = lib.getExe command;
            }
          ];
        };
      in

      [
        (codex.settings {
          # Not well supported by TOML, but hey, might as well try.
          "$schema" = "https://learn.chatgpt.com/docs/config-schema.json";

          # Everything must be vim.
          tui = {
            vim_mode_default = true;
            notification_method = "bel";

            # Disable the animating starfield. It's super distracting.
            whimsy = false;
          };

          # Updates are managed by Nix.
          check_for_update_on_startup = false;

          # Privacy.
          analytics.enabled = false;
          feedback.enabled = false;

          # Default tries VS Code.
          file_opener = "none";

          # Memories are a source of hidden, uncommitted behavior. Not a fan.
          features.memories = false;
        })

        # Inject CLAUDE.local.md into context, the way Claude Code does.
        (codex.settings { hooks.SessionStart = [ (commandHook localInstructionsHook) ]; })

        # Format edited files after `apply_patch`, the way Claude Code's auto-format
        # hook does. Codex surfaces `apply_patch` under the `Write`/`Edit` matcher
        # aliases, so this matcher mirrors the Claude one.
        (codex.settings {
          hooks.PostToolUse = [ (commandHook autoFormatHook // { matcher = "Edit|Write"; }) ];
        })
      ];
  };

  unit = define.group {
    includes = [
      codex.unit
      self.main
    ];
  };
}
