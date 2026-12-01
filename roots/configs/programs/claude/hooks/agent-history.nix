# Part of the `agent` nushell command. Saves bash history to a SQLite DB
# that's queried similar to nushell's `history` builtin.
{
  lib,
  nixpkgs,
  platform,
  define,
  ...
}:

let
  inherit (platform.programs) claude;
in

{
  unit = define.component {
    uses = {
      inherit (nixpkgs) pkgs;
      inherit (platform.pkgs) unstable;
    };

    provides =
      { pkgs, unstable }:

      let
        nu = lib.getExe unstable.nushell;

        # `--stdin` binds the hook payload to `$in`.
        command = pkgs.writeScript "agent-history" ''
          #!/usr/bin/env -S ${nu} --stdin --no-config-file
          ${builtins.readFile ./agent-history.nu}
        '';

        hook =
          event:
          claude.hook {
            inherit event command;
            matcher = "Bash";
          };
      in

      [
        (hook "PostToolUse")
        (hook "PostToolUseFailure")
      ];
  };
}
