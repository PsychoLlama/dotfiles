# `unlock`: one prompt after login for the keys I work with. The SSH key
# goes to the agent, and the identity that decrypts every secret to
# `$XDG_RUNTIME_DIR/age/admin`, where `just secrets` reads it. That is
# memory, gone at logout. On disk it stays wrapped in a passphrase.
{
  lib,
  user,
  platform,
  define,
  ...
}:

let
  inherit (user) home-manager;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) stable unstable; };

    provides =
      { stable, unstable }:

      let
        unlock = stable.writeShellApplication {
          name = "unlock";

          runtimeInputs = [
            # Post-quantum identities need 1.3 or later.
            stable.age

            # The agent's own, so both know the same key types.
            unstable.openssh
          ];

          text = ''
            wrapped="''${XDG_CONFIG_HOME:-$HOME/.config}/age/admin.age"
            unlocked="$XDG_RUNTIME_DIR/age/admin"

            umask 077

            if [ ! -e "$wrapped" ]; then
              echo "No admin identity yet. Making one: choose its passphrase." >&2
              mkdir --parents "$(dirname "$wrapped")"
              age-keygen -pq 2> /dev/null | age --passphrase --output "$wrapped"
            fi

            if [ ! -s "$unlocked" ]; then
              mkdir --parents "$(dirname "$unlocked")"
              age --decrypt --output "$unlocked" "$wrapped"
            fi

            ssh-add -l > /dev/null || ssh-add
          '';
        };
      in

      [
        (home-manager.module { home.packages = [ unlock ]; })
      ];
  };
}
