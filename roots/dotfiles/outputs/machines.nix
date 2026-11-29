# Every machine in the tree, as `nixosConfigurations.<name>`.
{
  lib,
  flake,
  units,
  define,
  ...
}:

{
  unit = define.unit {
    uses.machines = units.platform.nixos.machine;

    provides =
      { machines }:
      [
        (flake.output {
          nixosConfigurations = lib.listToAttrs (
            map (
              machine: lib.nameValuePair machine.name (lib.nixosSystem { inherit (machine) modules; })
            ) machines
          );
        })
      ];
  };
}
