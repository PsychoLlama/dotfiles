# What this flake offers besides machines.
{
  units,
  define,
  ...
}:

{
  # For each system.
  unit = define.group {
    includes = [
      units.system.package-set.main
      units.outputs.packages.unit
      units.outputs.dev-shell.unit
      units.outputs.graph.unit
      units.outputs.neovim.unit
    ];
  };
}
