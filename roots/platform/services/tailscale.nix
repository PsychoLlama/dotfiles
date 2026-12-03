# Tailscale, joined with a key.
{
  host,
  root,
  self,
  define,
  ...
}:

let
  tailscale = self;
  inherit (root) secrets;
  inherit (host) nixos;
in

{
  # A pre-authorized key that joins the tailnet.
  auth-key = define.fact secrets.vars.secret;

  unit = define.group {
    includes = [
      secrets.unit
      tailscale.main
    ];
  };

  main = define.component {
    uses = { inherit (tailscale) auth-key; };

    provides = { auth-key }: [
      (secrets.file {
        name = "vpn-key";
        file = auth-key;
      })

      (nixos.module (
        { config, ... }:

        {
          services.tailscale = {
            enable = true;
            authKeyFile = config.age.secrets.vpn-key.path;
          };
        }
      ))
    ];
  };
}
