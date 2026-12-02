{
  host,
  platform,
  define,
  ...
}:

let
  inherit (host) nixos;
in

{
  unit = define.component {
    provides = [
      (nixos.module (
        { config, lib, ... }:

        {
          services.tailscale = {
            enable = true;
            extraUpFlags = [ "--advertise-tags=tag:laptop" ];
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
}
