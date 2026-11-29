{
  lib,
  types,
  nixpkgs,
  flake,
  units,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (units.platform) host;
in

{
  # A NixOS module for the host.
  module = define.collection {
    scope = host.scope;
    type = t.module;
    combine = map self.lib.locate;
  };

  lib = {
    /**
      A module as its writer emitted it, wrapped so errors name the file
      of the unit that wrote it.

      # Type

      ```
      locate :: { file :: Path, value :: Module } -> Module
      ```
    */
    locate =
      { file, value }:
      {
        _file = file;
        imports = [ value ];
      };
  };

  unit = define.unit {
    uses = {
      inherit (host) name;
      inherit (nixpkgs) system;
      pkgs = nixpkgs.set;
      modules = self.module;
    };

    provides =
      {
        name,
        system,
        pkgs,
        modules,
      }:
      [
        (flake.nixos-configuration {
          ${name} = lib.nixosSystem {
            modules = modules ++ [
              {
                nixpkgs = {
                  inherit pkgs;
                  hostPlatform = system;
                };
              }
            ];
          };
        })
      ];
  };
}
