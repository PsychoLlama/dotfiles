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
        jq = lib.getExe unstable.jq;
      in

      [
        (claude.hook {
          event = "PostToolUse";
          matcher = "Write|Edit";

          command =
            pkgs.writers.writeDash "auto-format"
              # sh
              ''
                command -v treefmt >/dev/null 2>&1 || exit 0

                file_path=$(${jq} -r '.tool_input.file_path // ""')

                [ -z "$file_path" ] || [ ! -f "$file_path" ] && exit 0

                treefmt "$file_path" 2>/dev/null || true
              '';
        })
      ];
  };
}
