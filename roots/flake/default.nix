# What this flake offers that no system owns.
{ root, define, ... }:

{
  unit = define.group {
    includes = [
      root.overlays.unit
      root.templates.unit
    ];
  };
}
