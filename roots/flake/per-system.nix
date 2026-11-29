# What a flake returns once for each system.
{
  types,
  nixpkgs,
  units,
  self,
  define,
  ...
}:

let
  t = types;

  named =
    output:
    define.collection {
      scope = nixpkgs.scope;
      type = t.attrs-of t.path;
      combine = units.lib.combine [ output ];
    };
in

{
  # `packages.<system>`, by name.
  package = named "packages";

  # `devShells.<system>`, by name.
  dev-shell = named "devShells";

  # One system of the flake. It is a `nixpkgs.instance` that also offers
  # what is stated inside it.
  instance = nixpkgs.scope.instance (input: {
    label = input.system;

    type = {
      source = nixpkgs.source.type;
      system = nixpkgs.system.type;
    };

    includes = [
      (nixpkgs.source input.source)
      (nixpkgs.system input.system)
      nixpkgs.unit
      self.unit
    ];
  });

  unit = define.unit {
    uses = {
      system = nixpkgs.system;
      packages = self.package;
      shells = self.dev-shell;
    };

    provides =
      {
        system,
        packages,
        shells,
      }:
      [
        (units.output {
          packages.${system} = packages;
          devShells.${system} = shells;
        })
      ];
  };
}
