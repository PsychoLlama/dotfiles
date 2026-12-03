# What this flake offers that no system owns.
{
  inputs,
  lib,
  flake,
  platform,
  hosts,
  root,
  define,
  ...
}:

let
  inherit (root)
    agenix
    per-system
    rhizome
    templates
    ;
in

{
  # What the flake returns: `outputs = inputs: roots.flake.vars.outputs`.
  vars.outputs = rhizome.vars.evaluations.flake.collect flake.outputs;

  # Everything stated to get there.
  unit = define.group {
    includes = [
      (flake.inputs inputs)
      agenix.unit
      rhizome.unit
      templates.unit

      (map (
        system:
        flake.per-system.instance
          {
            source = inputs.nixpkgs;
            inherit system;
          }
          [
            platform.package-set.unit
            per-system.unit

            # Machines on one system share its package set.
            (map (host: host.unit) (lib.filter (host: host.vars.system == system) (lib.attrValues hosts)))
          ]
      ) (import inputs.systems))
    ];
  };
}
