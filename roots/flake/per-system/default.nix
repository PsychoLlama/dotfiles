# What this flake offers for each system.
{ units, define, ... }:

{
  unit = define.group {
    includes = [
      units.per-system.packages.unit
      units.per-system.dev-shell.unit
      units.per-system.graph.unit
      units.per-system.neovim.unit
    ];
  };
}
