# A machine that runs NixOS, offered as one of the flake's.
{
  host,
  flake,
  self,
  define,
  ...
}:

let
  inherit (host) nixos;
in

{
  # NixOS from the flake's nixpkgs, with Home Manager to mount each user's
  # modules.
  system = define.component {
    uses = { inherit (flake) inputs; };

    provides =
      { inputs }:
      [
        (nixos.builder inputs.nixpkgs.lib.nixosSystem)

        (nixos.module (
          { lib, ... }:

          {
            imports = [ inputs.home-manager.nixosModules.home-manager ];

            home-manager = {
              useGlobalPkgs = lib.mkDefault true;
              useUserPackages = lib.mkDefault true;
            };
          }
        ))
      ];
  };

  instance = host.scope.instance (input: {
    label = input.name;

    type.name = host.name.type;

    includes = [
      (host.name input.name)
      self.system
      nixos.mount.flake

      (nixos.module { networking.hostName = input.name; })
    ];
  });
}
