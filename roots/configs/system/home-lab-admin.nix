# Makes the machine an admin of the home lab: its deploy key and its hosts.
{
  host,
  user,
  platform,
  root,
  define,
  ...
}:

let
  inherit (host) nixos;
  inherit (root.profiles.home-lab) lab;
in

{
  unit = define.component {
    uses = {
      inherit lab;
      username = user.name;
    };

    provides = { lab, username }: [
      (nixos.module (
        { lib, ... }:

        {
          nix.settings = {
            trusted-users = [ username ]; # Needed by `colmena`.
            builders-use-substitutes = true;
          };

          # sshd serves the first host key of each type, and the agenix preset
          # registers an ed25519 key too. Ordering by file layout would silently
          # swap which key clients see.
          services.openssh.hostKeys = lib.mkBefore [
            {
              type = "ed25519";
              path = "/root/.ssh/home_lab";
              comment = "Home Lab deploy key";
            }
          ];

          programs.ssh = {
            extraConfig = ''
              # Tailscale
              Host ${lib.concatStringsSep " " (lib.attrNames lab.hosts)}
                User root

              # UniFi U6-Lite
              Host access-point.${lab.host-domain}
                User admin

              # LAN lookup
              Host *.${lab.host-domain}
                User root
            '';

            knownHosts = lib.concatMapAttrs (
              name: keys:
              lib.listToAttrs (
                lib.imap1 (
                  index: publicKey:
                  lib.nameValuePair "${name}-${toString index}" {
                    hostNames = [ name ];
                    inherit publicKey;
                  }
                ) keys
              )
            ) lab.hosts;
          };
        }
      ))
    ];
  };
}
