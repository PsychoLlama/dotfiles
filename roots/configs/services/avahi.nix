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
          services.avahi = {
            enable = lib.mkDefault true;
            nssmdns4 = lib.mkDefault true;
          };
        }
      ))
    ];
  };
}
