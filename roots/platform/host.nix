# A machine that runs NixOS, offered as one of the flake's.
{
  host,
  inputs,
  define,
  ...
}:

let
  inherit (host) nixos;
  inherit (inputs) home-manager nixpkgs;
in

{
  instance = host.scope.instance (input: {
    label = input.name;

    type.name = host.name.type;

    includes = [
      (host.name input.name)

      (nixos.builder nixpkgs.lib.nixosSystem)
      nixos.mount.flake

      (nixos.module { networking.hostName = input.name; })

      # Where each user's modules are mounted.
      (nixos.module (
        { lib, ... }:

        {
          imports = [ home-manager.nixosModules.home-manager ];

          home-manager = {
            useGlobalPkgs = lib.mkDefault true;
            useUserPackages = lib.mkDefault true;
          };
        }
      ))
    ];
  });
}
