# A package set, and what shapes it. Named after `import <nixpkgs> { }`.
{
  lib,
  types,
  units,
  self,
  define,
  ...
}:

let
  t = types;
in

{
  # Whatever owns one package set: a machine, or one system of a flake.
  scope = define.scope { };

  # `pkgs`. A unit that shapes the set cannot also read it.
  set = define.fact {
    scope = self.scope;
    type = t.attrs;
  };

  # `<nixpkgs>`: a path, or a flake input.
  source = define.fact {
    scope = self.scope;
    type = t.either t.path t.attrs;
  };

  system = define.fact {
    scope = self.scope;
    type = t.str;
  };

  # Applied in the order stated.
  overlays = define.collection {
    scope = self.scope;
    type = t.function;
  };

  instance = self.scope.instance (input: {
    label = input.system;

    type = {
      source = self.source.type;
      system = self.system.type;
    };

    includes = [
      (self.source input.source)
      (self.system input.system)
      self.unit
    ];
  });

  # Builds the set once for everything inside the instance.
  unit = define.unit {
    uses = {
      source = self.source;
      system = self.system;
      overlays = self.overlays;
      inherit (units.config) unfree-packages;
    };

    provides =
      {
        source,
        system,
        overlays,
        unfree-packages,
      }:
      [
        (self.set (
          import source {
            inherit system overlays;
            config.allowUnfreePredicate = pkg: lib.elem (lib.getName pkg) unfree-packages;
          }
        ))
      ];
  };
}
