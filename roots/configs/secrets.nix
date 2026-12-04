# Secrets decrypt with keys of their own: a post-quantum identity, and a
# host key beside sshd's until they are encrypted to the identity instead.
{
  lib,
  host,
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform) secrets;
  inherit (host) nixos;
  inherit (self.vars) identity key;
in

{
  # Made on the machine. It never leaves.
  vars.identity = "/var/lib/age/identity";
  vars.key = "/etc/ssh/ssh_host_agenix_key";

  main = define.component {
    uses = { inherit (platform.pkgs) stable; };

    provides = { stable }: [
      (secrets.identity.path identity)
      (secrets.identity.path key)

      (nixos.module {
        systemd.services.age-identity = {
          description = "Make the key secrets are decrypted with";
          wantedBy = [ "multi-user.target" ];
          unitConfig.ConditionPathExists = "!${identity}";

          serviceConfig = {
            Type = "oneshot";
            UMask = "0077";
          };

          script = ''
            mkdir --parents ${dirOf identity}
            ${lib.getExe' stable.age "age-keygen"} -pq --output ${identity}
          '';
        };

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
              path = key;
              comment = "agenix";
            }
          ];
        };
      })
    ];
  };

  unit = define.group {
    includes = [
      secrets.unit
      self.main
    ];
  };
}
