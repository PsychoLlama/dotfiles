# The way out of Home Manager is through it. A component writes a Home Manager
# module here until it owns its files itself.
{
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
    combine = map nixos.lib.locate;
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
