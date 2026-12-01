# What this flake offers that no system owns.
{ root, define, ... }:

{
  unit = define.group {
    includes = [
      root.templates.unit
    ];
  };
}
