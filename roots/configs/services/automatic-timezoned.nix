{ platform, define, ... }:

let
  inherit (platform) nixos;
in

{
  unit = define.component {
    provides = [
      (nixos.module ({ lib, ... }: { services.automatic-timezoned.enable = lib.mkDefault true; }))
    ];
  };
}
