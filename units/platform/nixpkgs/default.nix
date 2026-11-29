# The package set a machine is built from. What shapes it is named after
# the arguments of `import <nixpkgs> { }`.
{
  lib,
  types,
  units,
  inputs,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (units.platform) host nixos;
in

{
  # `pkgs`. A unit that shapes the set cannot also read it.
  set = define.fact {
    scope = host.scope;
    type = t.attrs;
  };

  system = define.fact {
    scope = host.scope;
    type = t.str;
  };

  # Applied in the order stated.
  overlays = define.collection {
    scope = host.scope;
    type = t.function;
  };

  # Builds the set once and hands the same one to NixOS.
  unit = define.unit {
    uses = {
      system = self.system;
      overlays = self.overlays;
      inherit (units.platform.nixpkgs.config) unfree-packages;
    };

    provides =
      {
        system,
        overlays,
        unfree-packages,
      }:

      let
        pkgs = import inputs.nixpkgs {
          inherit system overlays;
          config.allowUnfreePredicate = pkg: lib.elem (lib.getName pkg) unfree-packages;
        };
      in

      [
        (self.set pkgs)
        (nixos.module { nixpkgs.pkgs = pkgs; })
      ];
  };
}
