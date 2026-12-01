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

        # Own the shebang so we can pass `--stdin` (bind stdin to `$in`, required
        # because Claude Code's stdin is a socket) alongside `--no-config-file`.
        # `env -S` splits the arguments — a bare `#!<nu> --stdin --no-config-file`
        # would reach nushell as a single malformed argument.
        statusline = pkgs.writeScript "statusline" ''
          #!/usr/bin/env -S ${nu} --stdin --no-config-file
          ${builtins.readFile ./statusline.nu}
        '';
      in

      [
        (claude.settings {
          statusLine = {
            type = "command";
            command = "${statusline}";
          };
        })
      ];
  };
}
