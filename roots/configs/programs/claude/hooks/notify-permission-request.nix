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
    uses = { inherit (nixpkgs) pkgs; };

    provides =
      { pkgs }:
      [
        (claude.hook {
          event = "Notification";
          matcher = "permission_prompt";

          command = lib.getExe (
            pkgs.writeShellApplication {
              name = "notify-permission-request";
              runtimeInputs = [
                pkgs.unstable.jq
                pkgs.libnotify
              ];
              text = ''
                input=$(cat)
                message=$(echo "$input" | jq -r '.message // "Permission requested"')
                cwd=$(echo "$input" | jq -r '.cwd // ""')
                project=$(basename "$cwd")

                if [ -n "$project" ]; then
                  title="Claude Code ($project)"
                else
                  title="Claude Code"
                fi

                notify-send --urgency=normal --icon=dialog-question "$title" "$message"
              '';
            }
          );
        })
      ];
  };
}
