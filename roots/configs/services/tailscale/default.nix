# Joins the home lab's tailnet, as the laptop: the key says who it is.
# See: https://github.com/PsychoLlama/home-lab/
{
  host,
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform.services) tailscale;
  inherit (host) nixos;
  inherit (root.profiles.home-lab) lab;
in

{
  main = define.component {
    uses = { inherit lab; };

    provides = { lab }: [
      # Minted on the server's machine, and it never expires:
      #   headscale preauthkeys create --reusable --expiration 876000h \
      #     --tags tag:device.laptop
      (tailscale.auth-key ./key.age)

      (nixos.module {
        services.tailscale.extraUpFlags = [ "--login-server=${lab.vpn}" ];

        # Use systemd-resolved for DNS. Tailscale integrates with it to provide
        # split DNS (MagicDNS for tailnet, system DNS for everything else). This
        # also fixes DNS breaking after suspend/resume cycles.
        services.resolved.enable = true;
        networking.networkmanager.dns = "systemd-resolved";
      })
    ];
  };

  unit = define.group {
    includes = [
      root.secrets.unit
      tailscale.unit
      self.main
    ];
  };
}
