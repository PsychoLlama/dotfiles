{
  lib,
  nixpkgs,
  platform,
  define,
  ...
}:

let
  inherit (platform) home-manager programs user;
  inherit (platform.programs) claude git nushell;
in

{
  unit = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      trusted-directories = user.trusted-directory;
    };

    provides =
      { pkgs, trusted-directories }:

      let
        direnv = lib.getExe pkgs.unstable.direnv;
      in

      [
        (programs.lib.enable "direnv")

        (home-manager.module (
          { config, ... }:

          let
            # direnv needs absolute prefixes; expand a leading `~` to the home directory.
            toAbsolute =
              dir:
              if lib.hasPrefix "~/" dir then "${config.home.homeDirectory}/${lib.removePrefix "~/" dir}" else dir;
          in

          {
            programs.direnv = {
              # Its hook uses `let-env`, which Nushell removed.
              enableNushellIntegration = false;
              nix-direnv.enable = true;

              config = {
                global.hide_env_diff = true;

                whitelist.prefix = map toAbsolute trusted-directories;
              };
            };
          }
        ))

        (nushell.hooks.pre-prompt ''
          let direnv = (${direnv} export json | from json)
          let direnv = if $direnv == null { {} } else { $direnv }
          $direnv | load-env
        '')

        # Loads the project's environment into each Claude Code session.
        (claude.hook {
          event = "SessionStart";

          command = pkgs.writers.writeDash "inject-direnv" ''
            [ -z "''${CLAUDE_ENV_FILE:-}" ] && exit 0

            cat >> "''$CLAUDE_ENV_FILE" <<DIRENV
            eval "\$(${direnv} export bash 2>/dev/null)"
            DIRENV
          '';
        })

        # No trailing slash so it also matches the bare symlink worktrees use.
        (git.ignore ".direnv")
        (git.ignore ".envrc")
      ];
  };
}
