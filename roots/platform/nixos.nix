{
  lib,
  types,
  nixpkgs,
  flake,
  root,
  self,
  define,
  ...
}:

let
  nixos = self;
  t = types;
  inherit (root) host;
in

{
  # A NixOS module for the host.
  module = define.collection {
    scope = host.scope;
    type = t.module;
    combine = map nixos.lib.locate;
  };

  lib = {
    /**
      A module as its writer emitted it, wrapped so errors name the file
      of the component that wrote it.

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

  unit = define.component {
    uses = {
      inherit (host) name;
      inherit (nixpkgs) system;
      inherit (nixpkgs) pkgs;
      modules = nixos.module;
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
