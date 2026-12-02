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
      # Compressed. Defaults to 50% max of total RAM before paging to disk.
      # Competes with ARC for available memory.
      (nixos.module ({ zramSwap.enable = true; }))
    ];
  };
}
