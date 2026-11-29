# What this flake offers that no system owns.
{ units, define, ... }:

{
  unit = define.group {
    includes = [
      units.overlays.unit
      units.templates.unit
    ];
  };
}
