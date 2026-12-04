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
          # Used by Pipewire to get real-time thread priority.
          security.rtkit.enable = lib.mkDefault true;

          services.pipewire = {
            enable = lib.mkDefault true;
            audio.enable = lib.mkDefault true;
            alsa.enable = lib.mkDefault true;
            pulse.enable = lib.mkDefault true;

            # Segfaults when Xwayland exits.
            extraConfig.pipewire."99-disable-x11-bell"."context.properties"."module.x11.bell" = false;
          };
        }
      ))
    ];
  };
}
