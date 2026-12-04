# Secrets decrypt with a host key of their own, beside sshd's.
{
  host,
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform) secrets;
  inherit (host) nixos;
  inherit (self.vars) key;
in

{
  vars.key = "/etc/ssh/ssh_host_agenix_key";

  main = define.component {
    provides = [
      (secrets.identity.path key)

      (nixos.module {
        services.openssh = {
          enable = true;
          openFirewall = false;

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
