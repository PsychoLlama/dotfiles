# A flake's outputs, stated by units. Whoever calls `eval` collects `output`
# and returns it from `outputs`.
{
  lib,
  types,
  self,
  define,
  ...
}:

let
  t = types;

  # Merges attrsets down to the first value only one of them holds. A value
  # stated twice is an error.
  merge =
    path:
    lib.zipAttrsWith (
      name: values:
      if lib.length values == 1 then
        lib.head values
      else if lib.all (value: lib.isAttrs value && !lib.isDerivation value) values then
        merge (path ++ [ name ]) values
      else
        throw "flake: `${lib.showAttrPath (path ++ [ name ])}` is stated more than once"
    );

  # By name, from every statement.
  named =
    path: definition:
    define.collection (definition // { combine = self.lib.combine path; });
in

{
  lib = {
    /**
      A `combine` for a collection of attrsets stated by name. `path` is
      where the result lands in the outputs, for errors.

      # Type

      ```
      combine :: [String] -> [{ file, value :: AttrSet }] -> AttrSet
      ```
    */
    combine = path: entries: merge path (map (entry: entry.value) entries);
  };

  # The flake's `inputs`.
  inputs = define.fact { type = t.attrs; };

  # Anything a flake returns: `{ checks.x86_64-linux.lint = …; }`.
  output = define.collection {
    type = t.attrs;
    combine = entries: merge [ ] (map (entry: entry.value) entries);
  };

  # `overlays`, by name.
  overlay = named [ "overlays" ] { type = t.attrs-of t.function; };

  # `nixosConfigurations`, by name.
  nixos-configuration = named [ "nixosConfigurations" ] { type = t.attrs-of t.attrs; };

  # `rhizome.roots`, by name: what `rhizome.load` returned, for other flakes
  # to build on.
  root = named [ "rhizome" "roots" ] { type = t.attrs-of t.attrs; };

  # `templates`, by name.
  template = named [ "templates" ] {
    type = t.attrs-of {
      description = t.str;
      path = t.path;
    };
  };

  # Offers what no system owns.
  unit = define.unit {
    uses = {
      nixos-configurations = self.nixos-configuration;
      overlays = self.overlay;
      roots = self.root;
      templates = self.template;
    };

    provides =
      {
        nixos-configurations,
        overlays,
        roots,
        templates,
      }:
      [
        (self.output {
          nixosConfigurations = nixos-configurations;
          rhizome = { inherit roots; };
          inherit overlays templates;
        })
      ];
  };
}
