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
      (nixos.module ({ lib, ... }: { services.printing.enable = lib.mkDefault true; }))
    ];
  };
}
