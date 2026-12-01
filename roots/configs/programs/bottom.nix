{ platform, define, ... }:

let
  inherit (platform) home-manager programs;
in

{
  unit = define.component {
    provides = [
      (programs.lib.enable "bottom")

      (home-manager.module ({ programs.bottom.settings.flags.temperature_type = "f"; }))
    ];
  };
}
