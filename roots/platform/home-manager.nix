# Home Manager, given the modules components write for a user.
{
  lib,
  types,
  root,
  inputs,
  self,
  define,
  ...
}:

let
  t = types;
  inherit (root) nixos user;
in

{
  # A Home Manager module for the user.
  module = define.collection {
    scope = user.scope;
    type = t.module;
    combine = map (entry: lib.setDefaultModuleLocation entry.file entry.value);
  };

  # Hands what the user's scope wrote to their account.
  unit = define.component {
    uses = {
      inherit (user) identity;
      modules = self.module;
    };

    provides =
      { identity, modules }:
      [
        (nixos.module (
          { lib, ... }:
          {
            imports = [ inputs.home-manager.nixosModules.home-manager ];

            home-manager = {
              useGlobalPkgs = lib.mkDefault true;
              useUserPackages = lib.mkDefault true;
              users.${identity.username}.imports = modules;
            };
          }
        ))
      ];
  };
}
