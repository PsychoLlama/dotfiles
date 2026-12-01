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
      [
        (claude.hook {
          event = "PreToolUse";
          matcher = "Read|Edit|Write";

          command = lib.getExe (
            pkgs.writeShellApplication {
              name = "block-env-files";
              runtimeInputs = [ unstable.jq ];
              text = ''
                file_path=$(jq -r '.tool_input.file_path // ""')
                basename=$(basename "$file_path")

                if [ "$basename" = ".env" ]; then
                  echo "Access to .env files is blocked" >&2
                  exit 2
                fi
              '';
            }
          );
        })
      ];
  };
}
