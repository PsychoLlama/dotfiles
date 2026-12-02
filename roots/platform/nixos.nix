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
    combine = map (entry: lib.setDefaultModuleLocation entry.file entry.value);
  };

  unit = define.component {
    uses = {
      inherit (host) name;
      system = nixpkgs.host-platform;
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
        (flake.export.nixos-configurations {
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
