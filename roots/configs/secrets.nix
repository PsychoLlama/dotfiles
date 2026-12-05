# Secrets decrypt with a post-quantum identity the machine makes itself.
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
  inherit (self.vars) identity;
in

{
  # Made on the machine. It never leaves.
  vars.identity = "/var/lib/age/identity";

  main = define.component {
    uses = { inherit (platform.pkgs) stable; };

    provides = { stable }: [
      (secrets.identity.path identity)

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
