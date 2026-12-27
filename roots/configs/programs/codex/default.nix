{
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform.programs) codex;
  inherit (root.programs.codex) hooks;
in

{
  main = define.component {
    provides = [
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

        # The daemon copies Codex into `~/.codex` and updates it outside Nix.
        features.daemon_auto_start = false;
      })
    ];
  };

  unit = define.group {
    includes = [
      codex.unit
      self.main
      hooks.auto-format.unit
      hooks.local-instructions.unit
    ];
  };
}
