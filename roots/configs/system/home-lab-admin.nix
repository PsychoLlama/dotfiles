# Makes the machine an admin of the home lab: its deploy key, its hosts, and
# the identity its secrets are encrypted to.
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
  inherit (platform) secrets;
  inherit (root.profiles.home-lab) lab;
in

{
  unit = define.component {
    uses = {
      inherit lab;
      username = user.name;
    };

    provides = { lab, username }: [
      # My identity, made by `unlock`. It reads and edits every secret,
      # here as in the lab.
      (secrets.admin lab.admin)

      (nixos.module (
        { lib, ... }:

        {
          nix.settings = {
            trusted-users = [ username ]; # Needed by `colmena`.
            builders-use-substitutes = true;
          };

          # sshd runs only to make and hold the deploy key. Nothing
          # connects to it.
          services.openssh = {
            enable = true;
            openFirewall = false;

            # Tailscale accepts tailnet traffic ahead of the firewall.
            listenAddresses = [
              { addr = "127.0.0.1"; }
              { addr = "[::1]"; }
            ];

            settings = {
              PasswordAuthentication = false;
              KbdInteractiveAuthentication = false;
            };

            hostKeys = [
              {
                type = "ed25519";
                path = "/root/.ssh/home_lab";
                comment = "Home Lab deploy key";
              }
            ];
          };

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
