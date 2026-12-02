{
  user,
  lib,
  nixpkgs,
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform.user) trusted-directory;
  inherit (platform) programs;
  inherit (user) home-manager;
  inherit (platform.programs) claude git nushell;
in

{
  unit = define.group {
    includes = [
      (programs.enable "direnv")
      self.main
    ];
  };

  main = define.component {
    uses = {
      inherit (platform.pkgs) unstable;
      inherit (nixpkgs) pkgs;
      trusted-directories = trusted-directory;
    };

    provides =
      {
        pkgs,
        trusted-directories,
        unstable,
      }:

      let
        direnv = lib.getExe unstable.direnv;
      in

      [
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
