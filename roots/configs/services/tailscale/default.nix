# Joins the home lab's tailnet, as the laptop: the key says who it is.
# See: https://github.com/PsychoLlama/home-lab/
{
  host,
  root,
  self,
  define,
  ...
}:

let
  tailscale = self;
  inherit (host) nixos;
in

{
  # Where the tailnet's server is reached.
  vars.server = "https://vpn.selfhosted.city";

  main = define.component {
    provides = [
      (nixos.module (
        { config, ... }:

        {
          # Minted on the server's machine, and it never expires:
          #   headscale preauthkeys create --reusable --expiration 876000h \
          #     --tags tag:device.laptop
          age.secrets.vpn-key.file = ./key.age;

          services.tailscale = {
            enable = true;
            authKeyFile = config.age.secrets.vpn-key.path;
            extraUpFlags = [ "--login-server=${tailscale.vars.server}" ];
          };

          # Use systemd-resolved for DNS. Tailscale integrates with it to provide
          # split DNS (MagicDNS for tailnet, system DNS for everything else). This
          # also fixes DNS breaking after suspend/resume cycles.
          services.resolved.enable = true;
          networking.networkmanager.dns = "systemd-resolved";
        }
      ))
    ];
  };

  unit = define.group {
    includes = [
      # Its key is a secret.
      root.services.agenix.unit
      tailscale.main
    ];
  };
}
